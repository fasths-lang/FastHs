module Fhs.MirBounds where
import Fhs.Util
import Fhs.StrMap
import Fhs.Types
import Fhs.Mir
import Fhs.Dependent (Plan(..), DT(..), Aff(..))
import Fhs.Desugar (tblFcns)
import Fhs.Infer (CoreProg, cpTables)
import Fhs.Effects (installedSource)
import Fhs.Spec (Memo(..), SpecKey(..), Head(..), FExport(..))
import Fhs.MirFunctions (sameOperand)

-- An interval is either an integer value, a Str byte length, or a list's
-- signed packed span. The operand type distinguishes these meanings.
type Interval = Maybe (Int,Int)
type Limits = StrMap Interval
type Summaries = (StrMap [Interval],Limits)

interval :: Limits -> Operand -> Interval
interval _ (OInt n) = Just (n,n)
interval _ (OStr s) = Just (strLen s,strLen s)
interval env (OVar v) = case smLookup (mvName v) env of { Just x -> x; _ -> Nothing }
interval _ _ = Nothing

hull :: Interval -> Interval -> Interval
hull (Just (a,b)) (Just (c,d)) = Just (min a c,max b d)
hull _ _ = Nothing

addFits :: Int -> Int -> Bool
addFits a b = if b > 0 then a <= maxBound-b else a >= minBound-b

rhsInterval :: Limits -> Limits -> MRhs -> Interval
rhsInterval returns env rhs =
  let get = interval env
      add a b c d = if addFits a c && addFits b d then Just (a+c,b+d) else Nothing
  in case rhs of
    RAtom x -> get x
    RCall fn _ -> case smLookup fn returns of { Just x -> x; _ -> Nothing }
    RPrim p [x] | elemStr p ["fast.strLen","fast.listSpan","fast.intIdentity"] -> get x
    RPrim p [x] | strEq p "fast.listAlloc" ->
      case get x of { Just (a,b) -> Just (max 0 a,max 0 b); _ -> Nothing }
    RPrim p [_,_,n] | strEq p "fast.strSlice" -> get n
    RPrim p [x,y] ->
      case (get x,get y) of
        (_, Just (a,b)) | strEq p "fast.andI" && a >= 0 -> Just (0,b)
        (Just (a,b),Just (c,d)) ->
          if strEq p "+" then add a b c d
          else if strEq p "-" && c /= minBound then add a b (-d) (-c)
          else if strEq p "rem" && a >= 0 && c > 0 then Just (0,min b (d-1))
          else Nothing
        _ -> Nothing
    _ -> Nothing

-- Unknown incoming values win. Visit every syntactic call and every exit,
-- including cold arms, without assuming a call graph ordering.
summarize :: [Str] -> [MFun] -> Summaries
summarize external fs =
  let block fn env acc [] = acc
      block fn env acc (s:ss) =
        let walk = block fn env
            next state = block fn smEmpty state ss
        in case s of
          SSet v rhs ->
            let (calls,returns) = acc
                updated = case rhs of
                  RCall target xs ->
                    let args = map (interval env) xs
                        new = case smLookup target calls of { Just old -> zipWith hull old args; Nothing -> args }
                    in smInsert target new calls
                  _ -> calls
            in block fn (smInsert (mvName v) (rhsInterval smEmpty env rhs) env) (updated,returns) ss
          SReturn x ->
            let (calls,returns) = acc
                value = interval env x
                out = case smLookup fn returns of { Just old -> hull old value; Nothing -> value }
            in (calls,smInsert fn out returns)
          SIf _ t e -> next (walk (walk acc t) e)
          SSwitch _ alts d -> next (foldl (\a (_,b) -> walk a b) (walk acc d) alts)
          SRegion _ _ b -> next (walk acc b)
          SLoop b -> next (block fn smEmpty acc b)
          _ -> next acc
      (args,results) = foldl (\a f -> block (mfName f) smEmpty a (mfBody f)) (smEmpty,smEmpty) fs
  in (foldl (\m n -> smInsert n [] m) args external,results)

-- Keep source lengths, tests, and successful accesses on a dominating
-- path. Mutation of an element does not change the view's length. Always
-- reload the element even when an earlier load proved its bounds.
data Proof = Length Operand Operand | Test Operand Str Operand Operand
           | Below Operand Operand | Checked Operand Operand

references :: Operand -> Proof -> Bool
references v proof =
  let same = sameOperand v
  in case proof of
    Length n s -> same n || same s
    Test c _ a b -> same c || same a || same b
    Below i s -> same i || same s
    Checked i s -> same i || same s

testResult :: Limits -> Str -> Operand -> Operand -> Maybe Bool
testResult env p x y =
  let decide yes no = if yes then Just True else if no then Just False else Nothing
  in case (interval env x,interval env y) of
    (Just (a,b),Just (c,d)) ->
      if strEq p "<" then decide (b<c) (a>=d)
      else if strEq p ">=" then decide (a>=d) (b<c)
      else if strEq p ">" then decide (a>d) (b<=c)
      else if strEq p "<=" then decide (b<=c) (a>d)
      else Nothing
    _ -> Nothing

refine :: Operand -> Bool -> Limits -> [Proof] -> (Limits,[Proof])
refine cond yes env facts =
  let apply p x y =
        let less = (strEq p "<" && yes) || (strEq p ">=" && not yes)
            ge = (strEq p ">=" && yes) || (strEq p "<" && not yes)
            lower = case (x,interval env y) of
              (OVar v,Just (a,_)) | ge ->
                let (lo,hi) = case interval env x of { Just pair -> pair; Nothing -> (minBound,maxBound) }
                in smInsert (mvName v) (Just (max a lo,hi)) env
              _ -> env
            upper = case (x,interval env y) of
              (OVar v,Just (_,b)) | less && b > minBound ->
                let (lo,hi) = case interval env x of { Just pair -> pair; Nothing -> (minBound,maxBound) }
                in smInsert (mvName v) (Just (lo,min hi (b-1))) env
              _ -> lower
            more = if less then [Below x s | Length n s <- facts, sameOperand y n] else []
        in (upper,more ++ facts)
      find [] = (env,facts)
      find (Test v p a b:xs) | sameOperand cond v =
        if strEq p ">" then apply "<" b a else if strEq p "<=" then apply ">=" b a else apply p a b
      find (_:xs) = find xs
  in find facts

inBounds :: Limits -> [Proof] -> Operand -> Operand -> Bool
inBounds env facts s i =
  let matches x y = sameOperand i x && sameOperand s y
      seen (Checked x y) = matches x y
      seen _ = False
      below (Below x y) = matches x y
      below _ = False
      byRange = case interval env i of
        Just (lo,hi) | lo >= 0 ->
          any below facts || (case interval env s of
            Just (a,b) -> hi < a || (case operandMTy s of
              MList _ -> b < 0 && b /= minBound && hi < -b
              _ -> False)
            _ -> False)
        _ -> False
  in any seen facts || byRange

-- Nothing denotes an edge which does not reach the continuation. At a
-- join keep the convex hull for each live scalar and the intersection
-- of relational proofs. Unknown on either incoming edge remains unknown.
type BoundExit = Maybe (Limits,[Proof])

sameProof :: Proof -> Proof -> Bool
sameProof (Length a b) (Length x y) = sameOperand a x && sameOperand b y
sameProof (Below a b) (Below x y) = sameOperand a x && sameOperand b y
sameProof (Checked a b) (Checked x y) = sameOperand a x && sameOperand b y
sameProof (Test c p a b) (Test d q x y) =
  strEq p q && sameOperand c d && sameOperand a x && sameOperand b y
sameProof _ _ = False

joinBounds :: BoundExit -> BoundExit -> BoundExit
joinBounds Nothing b = b
joinBounds a Nothing = a
joinBounds (Just (xs,left)) (Just (ys,right)) =
  let ranges = [(k,hull a b) | (k,a@(Just _)) <- smToList xs,
                                 Just b@(Just _) <- [smLookup k ys]]
  in Just (smFromList ranges,filter (\p -> any (sameProof p) right) left)

-- A loop may enter its header from the preheader or any continue.
-- A proof survives all such edges when no operand is assigned anywhere
-- in the loop, including inside nested switches, regions and loops.
invariantBounds :: Limits -> [Proof] -> [MStmt] -> (Limits,[Proof])
invariantBounds env facts ss =
  let add m (SSet v _) = smInsert (mvName v) v m
      add m (SIf _ t e) = foldl add (foldl add m t) e
      add m (SSwitch _ arms other) = foldl (\a (_,b) -> foldl add a b) (foldl add m other) arms
      add m (SLoop b) = foldl add m b
      add m (SRegion _ v b) = foldl add (smInsert (mvName v) v m) b
      add m _ = m
      writes = foldl add smEmpty ss
      keep p = not (any (\v -> references (OVar v) p) (smVals writes))
  in (smFromList [(k,a) | (k,a) <- smToList env,not (smMember k writes)],filter keep facts)

boundsPass :: Bool -> Bool -> [Str] -> [MFun] -> [MFun]
boundsPass ranges bounds external fs =
  let (args,results) = if ranges then summarize external fs else (smEmpty,smEmpty)
      block env facts [] = ([],Just (env,facts))
      block env facts (s:ss) =
        let next stmt Nothing = (stmt:ss,Nothing)
            next stmt (Just (vals,proofs)) =
              let (rest,out) = block vals proofs ss in (stmt:rest,out)
        in case s of
          SSet v rhs ->
            let dest = OVar v
                saved = filter (not . references dest) facts
                update proof = if references dest proof && any (sameOperand dest) (rhsOperands rhs)
                               then saved else proof:saved
                (new,more) = case rhs of
                  RPrim p [x] | strEq p "fast.strLen" || strEq p "fast.listSpan" ->
                    (rhs,update (Length dest x))
                  RPrim p [x,i] | strEq p "fast.strAt" || strEq p "fast.packedAt" ->
                    let load = if bounds && inBounds env facts x i then RPrim (strAppend p "Known") [x,i] else rhs
                    in (load,update (Checked i x))
                  RPrim p [x,y] | elemStr p ["<",">",">=","<="] ->
                    let cmp = case testResult env p x y of { Just b | ranges -> RAtom (OBool b); _ -> rhs }
                    in (cmp,update (Test dest p x y))
                  _ -> (rhs,saved)
                vals = smInsert (mvName v) (rhsInterval results env rhs) env
            in next (SSet v new) (Just (vals,take 32 more))
          SIf c t e ->
            let branch yes b = let (vals,proofs) = refine c yes env facts in block vals proofs b
                (left,a) = branch True t
                (right,b) = branch False e
            in next (SIf c left right) (joinBounds a b)
          SSwitch x alts d ->
            let arm (k,b) = let (code,out) = block env facts b in ((k,code),out)
                arms = map arm alts
                (other,exit) = block env facts d
            in next (SSwitch x (map fst arms) other) (foldl joinBounds exit (map snd arms))
          SRegion cap v b ->
            let (body,out) = block env facts b
                after = case out of { Nothing -> Nothing; _ -> Just (invariantBounds env facts [s]) }
            in next (SRegion cap v body) after
          SLoop b ->
            let (vals,proofs) = invariantBounds env facts b
            in next (SLoop (fst (block vals proofs b))) Nothing
          _ -> next s Nothing
      apply f@(MFun name ps ret reg body) =
        let initial = case smLookup name args of
              Just vals -> smFromList (zip (map mvName ps) vals)
              Nothing -> smEmpty
        in MFun name ps ret reg (fst (block initial [] body))
  in map apply fs

-- Check the actual quantified slice contract, including both rows of
-- arguments in their source order. Subtraction in the guard is mathematical.
sliceContract :: DT -> Bool
sliceContract (Pi "Data.Sized.Size" off (Pi "Data.Sized.Size" len
              (Require [Aff c terms] (DF (DC "Data.Sized.Vec" [Aff a [(n,k)]] [DV x])
                                         (DC "Data.Sized.Vec" [Aff b [(m,h)]] [DV y]))))) =
  let has v coef = case lookupStr v terms of { Just i -> i == coef; _ -> False }
  in c == 0 && a == 0 && b == 0 && k == 1 && h == 1 &&
     length (nubStr [n,off,len]) == 3 && length terms == 3 &&
     has n 1 && has off (-1) && has len (-1) && strEq len m && strEq x y
sliceContract _ = False

matrixContract :: DT -> Bool
matrixContract (DF (DC "Data.Matrix.Sized.Mat" [Aff a [(m,k)],Aff b [(n,h)]] [])
                   (DF (DC "Data.Sized.Fin" [Aff c [(i,u)]] [])
                       (DF (DC "Data.Sized.Fin" [Aff d [(j,v)]] []) (DC "Double" [] [])))) =
  a == 0 && b == 0 && c == 0 && d == 0 && k == 1 && h == 1 && u == 1 && v == 1 &&
  not (strEq m n) && strEq m i && strEq n j
matrixContract _ = False

-- Recognize exactly the short-circuit disjunction generated for the
-- installed bounds guard. No hidden calls or writes can be discarded.
data BoundsCheck = CompareBound Str Operand Operand | SliceEnd Operand Operand Operand

guardChain :: MVar -> [BoundsCheck] -> [MStmt] -> Bool
guardChain flag [CompareBound p a b] [SSet v (RPrim q [x,y])] =
  mvarEq v flag && strEq p q && sameOperand a x && sameOperand b y
guardChain flag [SliceEnd size off len] [SSet d (RPrim "-" [n,i]), SSet v (RPrim ">" [k,OVar t])] =
  mvarEq v flag && mvarEq d t && sameOperand size n && sameOperand len k && sameOperand off i
guardChain flag (CompareBound p a b:rest) [SSet test (RPrim q [x,y]),SIf (OVar cond) [SSet v (RAtom (OBool True))] more] =
  mvarEq v flag && mvarEq test cond && strEq p q && sameOperand a x && sameOperand b y &&
  guardChain flag rest more
guardChain _ _ _ = False

-- Only clone the fallthrough of the actual installed worker. Preserve the
-- list helper (empty/reverse semantics), matrix tag switch, bit conversion
-- and the runtime byte-range check. Untyped entry points stay unchanged.
sliceBody :: [Str] -> MFun -> Maybe [MStmt]
sliceBody lengths (MFun _ [i,k,xs] _ _
  [SSet n (RCall g [OVar buf]),t,b,SIf (OVar flag) _
     ok@[SSet r (RPrim "fast.listSlice" [OVar view,OVar off,OVar len]),SReturn (OVar ret)]]) =
  let checks = [CompareBound "<" (OVar i) (OInt 0),CompareBound "<" (OVar k) (OInt 0),
                CompareBound ">" (OVar i) (OVar n),SliceEnd (OVar n) (OVar i) (OVar k)]
  in if elemStr g lengths && mvarEq buf xs && mvarEq view xs && mvarEq i off &&
        mvarEq k len && mvarEq r ret && guardChain flag checks [t,b]
     then Just ok else Nothing
sliceBody _ _ = Nothing

matrixBody :: MFun -> Maybe [MStmt]
matrixBody (MFun _ [mat,i,j] _ _
  [tag@(SSet t (RTag (OVar x))), SSwitch (OVar test)
    [(0,[row@(SSet m (RField (OVar a) 0 0)),col@(SSet n (RField (OVar b) 0 1)),
         buf@(SSet _ (RField (OVar c) 0 2)),cmp,branch,SIf (OVar flag) _ ok])] fallback]) =
  let checks = [CompareBound "<" (OVar i) (OInt 0),CompareBound ">=" (OVar i) (OVar m),
                CompareBound "<" (OVar j) (OInt 0),CompareBound ">=" (OVar j) (OVar n)]
  in if all (mvarEq mat) [x,a,b,c] && mvarEq t test && guardChain flag checks [cmp,branch]
     then Just [tag,SSwitch (OVar test) [(0,row:col:buf:ok)] fallback] else Nothing
matrixBody _ = Nothing

-- Inside loops, inline only workers already certified as a single load.
-- Use each call's own view and index. Neither the load nor its Fin producer
-- moves across an iteration boundary, even when the step has effects.
inlineLoopReads :: [Str] -> MFun -> MFun
inlineLoopReads readers (MFun name ps ty region body) =
  let block inside = map (stmt inside)
      stmt True (SSet v (RCall g args)) | elemStr g readers =
        SSet v (RPrim "fast.packedAtKnown" args)
      stmt _ (SLoop b) = SLoop (block True b)
      stmt i (SIf v a b) = SIf v (block i a) (block i b)
      stmt i (SSwitch v arms d) = SSwitch v (map (\(k,b) -> (k,block i b)) arms) (block i d)
      stmt i (SRegion cap v b) = SRegion cap v (block i b)
      stmt _ s = s
  in MFun name ps ty region (block False body)

-- Recognize the specialized, effect-free body, including the loop's
-- parallel assignment. A user callback with the same type is insufficient.
extremeStep :: MFun -> Maybe Int
extremeStep (MFun _ [acc,_,x] MInt _
  [SSet flag (RPrim op [OVar v,OVar a]),SIf (OVar test) [SReturn (OVar yes)] [SReturn (OVar no)]])
  | mvarEq x v && mvarEq acc a && mvarEq flag test && mvarEq x yes && mvarEq acc no =
    if strEq op "<" then Just 1 else if strEq op ">" then Just 2 else Nothing
extremeStep _ = Nothing

-- Operation identifiers are shared with fast_rt_reduce_int.
reductionOp :: Str -> Maybe Int
reductionOp p = lookupStr p [("+",0),("fast.xorI",3),("fast.orI",4),("fast.andI",5)]

reductionSeed :: Int -> Int
reductionSeed op =
  if op == 1 then maxBound else if op == 2 then minBound else if op == 5 then (-1) else 0

reductionLoop :: [Str] -> [Str] -> StrMap Int -> MFun -> Maybe Int
reductionLoop fins reads steps (MFun _ [v,i,a] MInt _
  [SSet xs (RAtom (OVar v1)), SSet ix (RAtom (OVar i1)), SSet acc (RAtom (OVar a1)),
   SLoop [SSet pos (RCall fin [OVar vs,OVar j]), SSet tag (RTag (OVar p)),
          SSwitch (OVar cond) [(0,[SReturn (OVar end)])]
            [SSet tag2 (RTag (OVar q)),SSwitch (OVar cond2) [(1,step)] [STrap _]]]]) =
  let combine _ val (RPrim op [OVar prev,OVar x])
        | mvarEq acc prev && mvarEq val x = reductionOp op
      combine idx val (RCall op [OVar prev,OVar index,OVar x])
        | mvarEq acc prev && mvarEq idx index && mvarEq val x = smLookup op steps
      combine _ _ _ = Nothing
      check [SSet idx (RField (OVar w) 1 0), SSet next (RPrim "+" [OVar k,OInt 1]),
             SSet val (RCall read [OVar buf,OVar off]), SSet total update,
             SSet t (RAtom (OVar t1)), SSet u (RAtom (OVar u1)), SSet z (RAtom (OVar z1)),
             SSet t2 (RAtom (OVar t3)), SSet u2 (RAtom (OVar u3)), SSet z2 (RAtom (OVar z3)),SContinue] =
        if elemStr read reads && mvarEq pos w && mvarEq ix k && mvarEq xs buf && mvarEq idx off &&
        mvarEq xs t1 && mvarEq next u1 && mvarEq total z1 &&
        mvarEq xs t2 && mvarEq ix u2 && mvarEq acc z2 && mvarEq t t3 && mvarEq u u3 && mvarEq z z3
        then combine idx val update else Nothing
      check _ = Nothing
  in if elemStr fin fins && mvarEq v v1 && mvarEq i i1 && mvarEq a a1 &&
     mvarEq xs vs && mvarEq ix j && mvarEq acc end && mvarEq pos p && mvarEq pos q &&
     mvarEq tag cond && mvarEq tag2 cond2 then check step else Nothing
reductionLoop _ _ _ _ = Nothing

sumContract :: DT -> Bool
sumContract (DF (DC "Data.Sized.Vec" [Aff n [(_,k)]] [DC "Int" [] []]) (DC "Int" [] [])) =
  n == 0 && k == 1
sumContract _ = False

extremeContract :: DT -> Bool
extremeContract (Require [Aff c [(x,k)]] t@(DF (DC _ [Aff _ [(y,_)]] _) _)) =
  sumContract t && c == (-1) && k == 1 && strEq x y
extremeContract _ = False

-- A block summary names the input view, offset and length. A fold
-- additionally carries its operation, a reusable view temporary, the
-- endpoint calculation and definitions subsumed by a later fusion.
data ReductionFact = ViewOf MVar Operand Operand
                   | FoldOf MVar Operand Operand Int MVar [MStmt] [MVar]

-- Collect uses across the whole function, including other branches and
-- loop exits. Only single-definition, single-use intermediates can go.
reductionCounts :: [MVar] -> [MStmt] -> (StrMap Int,StrMap Int)
reductionCounts ps body =
  let bump m v =
        let key = mvName v
            n = case smLookup key m of { Just i -> i; Nothing -> 0 }
        in smInsert key (n+1) m
      read m (OVar v) = bump m v
      read m _ = m
      visit (ds,us) (SSet v rhs) = (bump ds v,foldl read us (rhsOperands rhs))
      visit (ds,us) (SIf p a b) = foldl visit (foldl visit (ds,read us p) a) b
      visit (ds,us) (SSwitch p arms other) =
        foldl visit (foldl (\z (_,bs) -> foldl visit z bs) (ds,read us p) arms) other
      visit z (SLoop bs) = foldl visit z bs
      visit (ds,us) (SRegion p v bs) = foldl visit (bump ds v,read us p) bs
      visit (ds,us) (SReturn x) = (ds,read us x)
      visit (ds,us) (SPanic x) = (ds,read us x)
      visit (ds,us) (SExit x) = (ds,read us x)
      visit z _ = z
  in foldl visit (foldl bump smEmpty ps,smEmpty) body

-- Propagate intervals through interleaved reductions, independent pure
-- arithmetic and aliases. Reset at control-flow and effect boundaries.
-- A dynamic length addition is justified by the second slice's upper
-- bound. Reversal is sound for these commutative integer operations.
joinReductions :: [Str] -> [(Str,Int)] -> MFun -> MFun
joinReductions slices folds (MFun f ps ty reg body) =
  let (defs,uses) = reductionCounts ps body
      once table v = case smLookup (mvName v) table of { Just 1 -> True; _ -> False }
      fresh v = once defs v && storageEq (mvSt v) SReg
      private v = fresh v && once uses v
      stable (OInt i) = i >= 0
      stable (OVar v) = once defs v
      stable _ = False
      follows (OInt i) (OInt n) (OInt j) = addFits i n && i+n == j
      follows (OInt 0) n j = sameOperand n j
      follows i (OInt 0) j = sameOperand i j
      follows _ _ _ = False
      combine tmp (FoldOf a i n op view code _) (FoldOf b j m _ _ extra _) =
        let merge len more = Just (FoldOf a i len op view (code ++ extra ++ more) [])
        in if not (mvarEq a b && follows i n j) then Nothing else case (n,m) of
          (OInt u,OInt v) -> if addFits u v then merge (OInt (u+v)) [] else Nothing
          _ -> merge (OVar tmp) [SSet tmp (RPrim "+" [n,m])]
      combine _ _ _ = Nothing
      nested (SIf p a b) = SIf p (block a) (block b)
      nested (SSwitch p arms other) = SSwitch p [(i,block bs) | (i,bs) <- arms] (block other)
      nested (SLoop bs) = SLoop (block bs)
      nested (SRegion p v bs) = SRegion p v (block bs)
      nested stmt = stmt
      block ss =
        let step (env,discard,edits) stmt =
              let keep next = (next,discard,edits)
                  stop _ = keep smEmpty
                  find x = if private x then smLookup (mvName x) env else Nothing
                  bind dst fact = keep (smInsert (mvName dst) fact env)
                  fused dst gone (FoldOf a i n op view code _) =
                    let kill = foldl (\m v -> smInsert (mvName v) () m) discard gone
                        emit = code ++ [SSet view (RPrim "fast.listSlice" [OVar a,i,n]),
                                        SSet dst (RPrim "fast.reduceInt" [OVar view,OInt op])]
                        next = smInsert (mvName dst) (FoldOf a i n op view code [dst]) env
                    in (next,kill,smInsert (mvName dst) emit edits)
                  fused _ _ _ = keep env
              in case stmt of
                SSet dst (RCall s [i,n,OVar a]) | elemStr s slices && stable i && stable n && once defs a ->
                  bind dst (ViewOf a i n)
                SSet dst (RCall g [OVar v]) -> case (lookupStr g folds,find v) of
                  (Just op,Just (ViewOf a i n)) -> bind dst (FoldOf a i n op v [] [v,dst])
                  (Just _,_) -> keep env
                  _ -> stop ()
                SSet dst (RAtom (OVar v)) -> case find v of
                  Just (FoldOf a i n op view code gone) -> bind dst (FoldOf a i n op view code (dst:gone))
                  _ -> keep env
                SSet _ (RAtom _) -> keep env
                SSet dst (RPrim p [OVar x,OVar y]) | fresh dst ->
                  case (reductionOp p,find x,find y) of
                    (Just op,Just l@(FoldOf _ _ _ left _ _ xs),Just r@(FoldOf _ _ _ right _ _ ys))
                      | op == left && op == right ->
                        case combine x l r of
                          Just z -> fused dst (xs ++ ys) z
                          Nothing -> case combine x r l of
                            Just z -> fused dst (xs ++ ys) z
                            Nothing -> keep env
                    _ -> if elemStr p ["+","-","*","fast.andI","fast.orI","fast.xorI"] then keep env else stop ()
                SSet _ (RPrim p _) | elemStr p ["+","-","*","fast.andI","fast.orI","fast.xorI"] -> keep env
                _ -> stop ()
            (_,removed,changes) = foldl step (smEmpty,smEmpty,smEmpty) ss
            render s@(SSet v _) =
              if smMember (mvName v) removed then [] else case smLookup (mvName v) changes of
                Just code -> code
                Nothing -> [s]
            render s = [nested s]
        in concatMap render ss
  in MFun f ps ty reg (block body)

mulContract :: DT -> Bool
mulContract (DF (DC "Data.Matrix.Sized.Mat" [Aff a [(m,u)],Aff b [(k,v)]] [])
             (DF (DC "Data.Matrix.Sized.Mat" [Aff c [(j,w)],Aff d [(n,x)]] [])
                 (DC maybeName [] [DC "Data.Matrix.Sized.Mat" [Aff e [(r,y)],Aff f [(s,z)]] []]))) =
  elemStr maybeName ["FastPrelude.Maybe","Maybe"] &&
  all (\i -> i == 0) [a,b,c,d,e,f] && all (\i -> i == 1) [u,v,w,x,y,z] &&
  length (nubStr [m,k,n]) == 3 && strEq k j && strEq m r && strEq n s
mulContract _ = False

-- Specialize only the guarded success path of tryMul. The checked
-- signature supplies k == j. Retain both tag switches, allocation guard,
-- kernel mode and the original order of all six primitive operands.
mulKernel :: Int -> MFun -> MVar -> MVar -> MVar -> [MStmt] -> Maybe [MStmt]
mulKernel choice (MFun _ [mode,a,b] _ _
  [SSet ta (RTag (OVar a0)),SSwitch (OVar u)
    [(0,[SSet m (RField (OVar a1) 0 0),SSet k (RField (OVar a2) 0 1),SSet p (RField (OVar a3) 0 2),
         SSet tb (RTag (OVar b0)),SSwitch (OVar v)
           [(0,[SSet j (RField (OVar b1) 0 0),SSet n (RField (OVar b2) 0 1),SSet q (RField (OVar b3) 0 2),
                SSet flag (RPrim "/=" [OVar left,OVar right]),SIf (OVar test) _ body])] [badB@(STrap _)]])]
    [badA@(STrap _)]]) x y dst cont =
  let wrap step =
        [SSet ta (RTag (OVar x)),SSwitch (OVar ta)
          [(0,[SSet m (RField (OVar x) 0 0),SSet k (RField (OVar x) 0 1),SSet p (RField (OVar x) 0 2),
               SSet tb (RTag (OVar y)),SSwitch (OVar tb)
                 [(0,SSet n (RField (OVar y) 0 1):SSet q (RField (OVar y) 0 2):step)] [badB]])] [badA]]
  in case body of
    [SSet buf (RPrim "fast.matmulF64" [OVar how,OVar r,OVar h,OVar s,OVar ap,OVar bp]),
     SSet out con@(RCon _ 0 [OVar rows,OVar cols,OVar bytes]),SReturn (OVar ret)]
      | all (mvarEq a) [a0,a1,a2,a3] && all (mvarEq b) [b0,b1,b2,b3] &&
        mvarEq ta u && mvarEq tb v && mvarEq k left && mvarEq j right && mvarEq flag test &&
        mvarEq mode how && mvarEq m r && mvarEq k h && mvarEq n s && mvarEq p ap && mvarEq q bp &&
        mvarEq m rows && mvarEq n cols && mvarEq buf bytes && mvarEq out ret ->
          let call = RPrim "fast.matmulF64" [OInt choice,OVar m,OVar k,OVar n,OVar p,OVar q]
          in Just (wrap (SSet buf call:SSet dst con:cont))
    _ -> Nothing
mulKernel _ _ _ _ _ _ = Nothing

specializeMul :: [(Str,Int)] -> StrMap (Int,MFun) -> MFun -> MFun
specializeMul typed kernels fn@(MFun f [a,b] ty reg
  [rows,cols,fit,SIf test (SSet dst (RCall g [OVar x,OVar y]):cont) failure]) =
  case (lookupStr f typed,smLookup g kernels) of
    (Just choice,Just (mode,kernel)) | choice == mode && mvarEq a x && mvarEq b y && reg == mfInRegion kernel ->
      case mulKernel choice kernel a b dst cont of
        Just step -> MFun f [a,b] ty reg [rows,cols,fit,SIf test step failure]
        Nothing -> fn
    _ -> fn
specializeMul _ _ fn = fn

-- The raw kernels have other callers. Only replace the call made by
-- an installed indexed adapter with the authenticated signature below.
spmvContract :: DT -> Bool
spmvContract (DF (DC "Numeric.Sparse.Sized.CSR" [Aff a [(m,p)],Aff b [(n,q)],Aff c [(z,r)]] [])
              (DF (DC "Data.Sized.Vec" [Aff d [(x,s)]] [DC "Double" [] []])
                  (DC "FastPrelude.Maybe" [] [DC "Data.Sized.Vec" [Aff e [(y,t)]] [DC "Double" [] []]]))) =
  all (\i -> i == 0) [a,b,c,d,e] && all (\i -> i == 1) [p,q,r,s,t] &&
  length (nubStr [m,n,z]) == 3 && strEq n x && strEq m y
spmvContract _ = False

-- Match the full comparison and argument order, leaving both paths of
-- the original worker intact. In particular the callee retains all CSR
-- checks and the adapter still validates the resulting vector length.
sparseContinuation :: [Str] -> [Str] -> [Str] -> MFun -> Maybe Str
sparseContinuation columns lengths targets (MFun _ [mat,vec] _ _
  [SSet n (RCall cols [OVar a]),SSet k (RCall len [OVar v]),
   SSet flag (RPrim "/=" [OVar u,OVar w]),SIf (OVar test)
     [SSet no (RCon _ 0 []),SReturn (OVar miss)]
     [SSet dst (RCall g [OVar b,OVar x]),SReturn (OVar ret)]]) =
  if elemStr cols columns && elemStr len lengths && elemStr g targets &&
     mvarEq mat a && mvarEq mat b && mvarEq vec v && mvarEq vec x &&
     mvarEq n u && mvarEq k w && mvarEq flag test && mvarEq no miss && mvarEq dst ret
  then Just g else Nothing
sparseContinuation _ _ _ _ = Nothing

mediaContract :: Str -> DT -> Bool
mediaContract family (DF (DC left [Aff a [(n,p)]] [])
                     (DF (DC right [Aff b [(m,q)]] [])
                         (DC "FastPrelude.Maybe" [] [DC out [Aff c [(k,r)]] []]))) =
  all (strEq family) [left,right,out] && strEq n m && strEq n k &&
  a == 0 && b == 0 && c == 0 && p == 1 && q == 1 && r == 1
mediaContract _ _ = False

-- Check the exact byte guard and kernel of the raw media operation.
-- Neither a different stride nor a different blend mode is admissible.
mediaGuard :: Int -> Int -> MFun -> Bool
mediaGuard stride mode (MFun _ [a,b] _ _
  [SSet x (RPrim "fast.strLen" [OVar p]),SSet y (RPrim "fast.strLen" [OVar q]),
   SSet eq (RPrim "==" [OVar u,OVar v]),SIf (OVar cond)
     [SSet z (RPrim "fast.strLen" [OVar w]),SSet r (RPrim "rem" [OVar n,OInt d]),
      SSet yes (RPrim "==" [OVar h,OInt 0])]
     [SSet no (RAtom (OBool False))],
   SIf (OVar test)
     [SSet buf (RPrim "fast.mediaKernel" [OInt op,OVar i,OVar j]),
      SSet ok (RCon _ 1 [OVar bytes]),SReturn (OVar out)]
     [SSet none (RCon _ 0 []),SReturn (OVar miss)]]) =
  stride == d && mode == op && all (mvarEq a) [p,w,i] && all (mvarEq b) [q,j] &&
  mvarEq x u && mvarEq y v && mvarEq eq cond && mvarEq z n && mvarEq r h &&
  mvarEq yes test && mvarEq no test && mvarEq buf bytes && mvarEq ok out && mvarEq none miss
mediaGuard _ _ _ = False

-- Follow the Just branch of the adapter, preserving its own result
-- layout. A length match cannot justify changing channel order.
mediaBody :: Int -> MVar -> MVar -> MVar -> [MStmt] -> Maybe [MStmt]
mediaBody mode a b result
  [SSet t (RTag (OVar p)),SSwitch (OVar u)
     [(1,[SSet buf (RField (OVar q) 1 0),con@(SSet out (RCon _ 1 [OVar bytes])),ret@(SReturn (OVar r))])] _] =
  if mvarEq t u && mvarEq result p && mvarEq result q && mvarEq buf bytes && mvarEq out r
  then Just [SSet buf (RPrim "fast.mediaKernel" [OInt mode,OVar a,OVar b]),con,ret]
  else Nothing
mediaBody _ _ _ _ _ = Nothing

-- Consume the checked contract before inlining or merging can obscure the
-- identity of the two workers. A specialization key is compiler metadata,
-- never a substring of the emitted symbol. The generic (!) worker can also
-- have unchecked callers and must keep its original trap.
indexedBounds :: Plan -> CoreProg -> Memo -> MProg -> MProg
indexedBounds (Plan _ sigs prefix _ _) cp (Memo buckets _) input@(MProg ls fs root exports) =
  let contract = case smLookup "Data.Sized.index" sigs of
        Just (DF (DC "Data.Sized.Vec" [Aff a [(n,k)]] [DV x])
                 (DF (DC "Data.Sized.Fin" [Aff b [(m,h)]] []) (DV y))) ->
          a == 0 && b == 0 && h == 1 && k == 1 && strEq n m && strEq x y
        _ -> False
      external = root : map (\(FExport _ f _ _ _) -> f) exports ++ map snd (parallelSites fs)
      allowed g check = case smLookup g sigs of { Just t -> check t; _ -> False }
      workers g types arity =
        case smLookup g (tblFcns (cpTables cp)) of
          Just (loc,_) | installedSource prefix g loc ->
            case smLookup (strAppend "G:" g) buckets of
              Just keys -> [f | (SpecKey _ [] (HGlobal name ts) args,f) <- keys,
                                 strEq g name, length ts == types, length args == arity, not (elemStr f external)]
              Nothing -> []
          _ -> []
      typed = if contract then workers "Data.Sized.index" 1 2 else []
      vectors = workers "Data.Vector.!" 1 2
      lengths = workers "Data.Vector.length" 1 1
      slice = "Data.Sized.slice"
      matrix = "Data.Matrix.Sized.at"
      sliced = if allowed slice sliceContract then workers slice 1 3 else []
      accessed = if allowed matrix matrixContract then workers matrix 0 3 else []
      rawSlices = workers "Data.Vector.slice" 1 3
      rawMatrices = workers "Data.Matrix.at" 0 3
      options = smFromList [(mfName fn,fn) | fn <- fs, elemStr (mfName fn) (rawSlices ++ rawMatrices)]
      exact [x,i] [OVar a,OVar b] result (OVar ret) =
        case (mvTy x,mvTy i) of
          (MList _,MInt) -> mvarEq x a && mvarEq i b && mvarEq result ret
          _ -> False
      exact _ _ _ _ = False
      reader (MFun name ps _ _ [SSet v (RPrim "fast.packedAt" xs),SReturn r]) =
        elemStr name vectors && exact ps xs v r
      reader _ = False
      readers = map mfName (filter reader fs)
      rewrite fn@(MFun f ps ret reg [SSet v (RCall g xs),SReturn r]) =
        if elemStr f typed && elemStr g readers && exact ps xs v r
        then MFun f ps ret reg [SSet v (RPrim "fast.packedAtKnown" xs),SReturn r]
        else if length ps == 3 && length xs == 3 && all (\(p,x) -> sameOperand (OVar p) x) (zip ps xs) &&
                sameOperand r (OVar v)
        then case smLookup g options of
          Just callee | reg == mfInRegion callee && mtyEq ret (mfRet callee) &&
                        length (mfParams callee) == 3 &&
                        all (\(a,b) -> mtyEq (mvTy a) (mvTy b)) (zip ps (mfParams callee)) ->
            let fast = if elemStr f sliced && elemStr g rawSlices then sliceBody lengths callee
                       else if elemStr f accessed && elemStr g rawMatrices then matrixBody callee
                       else Nothing
            in case fast of
                 Just body -> MFun f (mfParams callee) ret reg body
                 Nothing -> fn
          _ -> fn
        else fn
      rewrite fn = fn
      output = map rewrite fs
      direct = [g | MFun g _ _ _ [SSet _ (RPrim "fast.packedAtKnown" _),SReturn _] <- output, elemStr g typed]
      sumName = "Data.Sized.sumInt"
      select name mode test = if allowed name test then [(g,mode) | g <- workers name 0 1] else []
      candidates = select sumName 0 sumContract ++ select "Data.Sized.minimumInt" 1 extremeContract ++
                   select "Data.Sized.maximumInt" 2 extremeContract ++ select "Data.Sized.xorInt" 3 sumContract ++
                   select "Data.Sized.orInt" 4 sumContract ++ select "Data.Sized.andInt" 5 sumContract
      fins = workers "Data.Sized.finFor" 1 2
      steps = smFromList [(mfName fn,k) | fn <- fs, Just k <- [extremeStep fn]]
      loops = smFromList [(mfName fn,k) | fn <- fs, Just k <- [reductionLoop fins direct steps fn]]
      folds = smFromList [(g,k) | MFun g [acc,v] MInt _ [SSet r (RCall h [OVar x,OInt 0,OVar y]),SReturn (OVar z)] <- fs,
                   Just k <- [smLookup h loops], mvarEq x v, mvarEq acc y, mvarEq r z]
      seeds = smFromList [(g,n) | MFun g [] MInt _ [SReturn (OInt n)] <- fs]
      reduce fn@(MFun g [v] MInt reg body) =
        let ints = case mvTy v of
              MList i -> case listElement (nth ls i) of { Just MInt -> True; _ -> False }
              _ -> False
            choose seed h x r y = case (lookupStr g candidates,smLookup h folds) of
              (Just op,Just k) | op == k && mvarEq v x && mvarEq r y && ints &&
                seed == reductionSeed op ->
                  MFun g [v] MInt reg [SSet r (RPrim "fast.reduceInt" [OVar v,OInt op]),SReturn (OVar r)]
              _ -> fn
        in case body of
             [SSet r (RCall h [OInt seed,OVar x]),SReturn (OVar y)] -> choose seed h x r y
             [SSet a (RCall source []),SSet r (RCall h [OVar b,OVar x]),SReturn (OVar y)]
               | mvarEq a b -> case smLookup source seeds of
                 Just seed -> choose seed h x r y
                 Nothing -> fn
             _ -> fn
      reduce fn = fn
      reduced = if null candidates then output else map reduce output
      sums = [(g,k) | MFun g _ _ _ [SSet _ (RPrim "fast.reduceInt" [_,OInt k]),SReturn _] <- reduced,
                      (name,op) <- candidates, strEq name g,op == k]
      views = [g | MFun g _ _ _ [SSet _ (RPrim "fast.listSlice" _),SReturn _] <- reduced, elemStr g sliced]
      joined = if null sums then reduced else map (joinReductions views sums) reduced
      multiply suffix mode =
        let typedName = strAppend "Data.Matrix.Sized.tryMul" suffix
            rawName = strAppend "Data.Matrix.multiply" suffix
            adapters = if allowed typedName mulContract then workers typedName 0 2 else []
        in ([(f,mode) | f <- adapters],[(f,mode) | f <- workers rawName 0 2])
      modes = [multiply "" 0,multiply "Native" 1,multiply "Fast" 2]
      products = concatMap fst modes
      rawMul = concatMap snd modes
      withMode = workers "Data.Matrix.multiplyWith" 0 3
      kernels = smFromList [(g,(k,kernel)) |
        MFun g [a,b] _ reg [SSet r (RCall h [OInt k,OVar x,OVar y]),SReturn (OVar ret)] <- fs,
        Just mode <- [lookupStr g rawMul], k == mode, elemStr h withMode,
        mvarEq a x, mvarEq b y, mvarEq r ret,
        kernel <- fs, strEq h (mfName kernel), reg == mfInRegion kernel]
      specialized = if null products then joined else map (specializeMul products kernels) joined
      spmv = "Numeric.Sparse.Sized.spmv"
      sparse = if allowed spmv spmvContract then workers spmv 0 2 else []
      rawSparse = workers "Numeric.Sparse.multiplyVector" 0 2
      matched = workers "Numeric.Sparse.multiplyMatched" 0 2
      cols = workers "Numeric.Sparse.columns" 0 1
      continuations = smFromList [(mfName raw,(mfInRegion raw,g)) | raw <- fs,
        elemStr (mfName raw) rawSparse, Just g <- [sparseContinuation cols lengths matched raw]]
      media family op raw stride mode =
        let name = strAppend "Data.Media.Sized." op
            wrappers = if allowed name (mediaContract (strAppend "Data.Media.Sized." family))
                       then workers name 0 2 else []
            targets = workers (strAppend "Data.Media." raw) 0 2
        in [(f,(mfName fn,mfInRegion fn,mode)) | f <- wrappers, fn <- fs,
            elemStr (mfName fn) targets, mediaGuard stride mode fn]
      adapters = smFromList (media "RGBA" "over" "overRGBA" 4 3 ++ media "PCM16" "mix" "mixPCM16" 2 1)
      adapt fn@(MFun f ps@[a,b] ty reg (SSet dst (RCall g args@[OVar x,OVar y]):rest))
        | mvarEq a x && mvarEq b y =
        if elemStr f sparse then case smLookup g continuations of
          Just (region,h) | reg == region -> MFun f ps ty reg (SSet dst (RCall h args):rest)
          _ -> fn
        else case smLookup f adapters of
          Just (h,region,mode) | strEq h g && reg == region -> case mediaBody mode a b dst rest of
            Just body -> MFun f ps ty reg body
            Nothing -> fn
          _ -> fn
      adapt fn = fn
      shaped = if null sparse && smSize adapters == 0 then specialized else map adapt specialized
  in if null typed && null sliced && null accessed && null products && null sparse && smSize adapters == 0 then input
     else MProg ls (if null direct then shaped else map (inlineLoopReads direct) shaped) root exports
