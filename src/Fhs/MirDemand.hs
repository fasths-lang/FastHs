module Fhs.MirDemand where

import Fhs.Util
import Fhs.StrMap
import Fhs.Types
import Fhs.Mir
import Fhs.MirFunctions (sameOperand, mapInputs, renameBlock)

-- Local rewrites only receive complete basic sequences. A region result,
-- join or loop edge is never an implicit continuation of a sequence.
mapBlocks :: ([MStmt] -> [MStmt]) -> [MStmt] -> [MStmt]
mapBlocks rewrite body =
  let descend = mapBlocks rewrite
      one (SIf x t e) = SIf x (descend t) (descend e)
      one (SSwitch x choices d) = SSwitch x [(k,descend b) | (k,b) <- choices] (descend d)
      one (SRegion cap dst b) = SRegion cap dst (descend b)
      one (SLoop b) = SLoop (descend b)
      one s = s
  in rewrite (map one body)

nested :: MStmt -> [[MStmt]]
nested (SIf _ t e) = [t,e]
nested (SSwitch _ arms d) = d : map snd arms
nested (SRegion _ _ b) = [b]
nested (SLoop b) = [b]
nested _ = []

-- Demand facts are valid only for immutable names. MIR back-edge assignments
-- and join destinations deliberately invalidate them.
type Counts = StrMap Int

countOf :: Counts -> MVar -> Int
countOf m v = case smLookup (mvName v) m of { Just k -> k; Nothing -> 0 }

productType :: [Layout] -> MTy -> Bool
productType ls (MData i) = not (layoutHasTag (nth ls i)) && length (lyCons (nth ls i)) == 1
productType _ _ = False

-- A single-constructor record has no tag test. Do this before computing
-- demand so unused pattern fields do not count as escapes.
normalizeProducts :: [Layout] -> [MStmt] -> [MStmt]
normalizeProducts ls =
  let single a = productType ls (operandMTy a)
      go (SSet t (RTag a):SSwitch (OVar k) alts def:rest)
        | single a && mvarEq t k =
          let selected = case lookup 0 alts of { Just b -> b; Nothing -> def }
          in SSet t (RAtom (OInt 0)) :
             (if stmtsTerminate selected then selected else selected ++ go rest)
      go (SSet t (RTag a):ss) | single a = SSet t (RAtom (OInt 0)) : go ss
      go (s:ss) = if not (null ss) && stmtTerminates s then [s] else s : go ss
      go [] = []
  in mapBlocks go

-- Propagate projections of local products and known alternatives. Snapshot
-- sources must not be loop-carried. Never replace a boxed allocation, or
-- read a field of the wrong constructor.
forwardProducts :: Counts -> [MStmt] -> [MStmt]
forwardProducts defs =
  let stable (OVar v) = countOf defs v == 1
      stable _ = True
      resolve copies o@(OVar v) = case smLookup (mvName v) copies of
        Just x -> x
        Nothing -> o
      resolve _ o = o
      walk copies products [] = []
      walk copies products (s:ss) =
        let readOp = resolve copies
            block = walk copies products
            -- Removing a switch can expose a trap. Propagate the new
            -- terminator through nested joins and region scopes too.
            keep stmt = if not (null ss) && stmtTerminates stmt then [stmt] else stmt : block ss
            product (OVar v) = smLookup (mvName v) products
            product _ = Nothing
            select rhs = case rhs of
              RField x t i -> case product x of
                Just (k,xs) | t == k && i >= 0 && i < length xs -> RAtom (nth xs i)
                _ -> rhs
              RTag x -> case product x of { Just (k,_) -> RAtom (OInt k); _ -> rhs }
              _ -> rhs
        in case s of
          SSet v rhs ->
            let r = select (mapInputs readOp rhs)
                bind = SSet v r
                unique = countOf defs v == 1
            in case r of
              RCon _ tag xs | unique && all stable xs ->
                bind : walk copies (smInsert (mvName v) (tag,xs) products) ss
              RAtom x | unique && stable x ->
                bind : walk (smInsert (mvName v) x copies) products ss
              _ -> keep bind
          SIf x t e -> keep (SIf (readOp x) (block t) (block e))
          SSwitch x arms d -> case readOp x of
            OInt k ->
              let selected = block (case lookup k arms of { Just b -> b; Nothing -> d })
              in if stmtsTerminate selected then selected else selected ++ block ss
            other -> keep (SSwitch other [(k,block b) | (k,b) <- arms] (block d))
          SRegion cap v b -> keep (SRegion (readOp cap) v (block b))
          SLoop b -> keep (SLoop (block b))
          SReturn x -> keep (SReturn (readOp x))
          _ -> keep s
  in walk smEmpty smEmpty

-- A passthrough argument must be present on every return edge, including
-- dead-looking alternatives. Traps have no result and stay on their edge.
-- With a known projection instead, residual full returns can be projected
-- in the callee without assuming anything about the unselected field.
returnFields :: Int -> [MStmt] -> Maybe [(Operand,Operand)]
returnFields layout =
  let collect acc [] = acc
      collect Nothing _ = Nothing
      collect (Just pairs) [SSet v (RCon i 0 [x,y]),SReturn (OVar r)]
        | i == layout && mvarEq v r = Just ((x,y):pairs)
      collect _ (SReturn _:_) = Nothing
      collect acc (s:ss) = collect (foldl collect acc (nested s)) ss
  in collect (Just [])

-- The field not returned is either an unchanged argument, or projected
-- away by every caller. Unknown consumers veto the latter transformation.
data ResultPlan = ResultPlan Int Int MTy (Maybe Int)

type DemandInfo = (MFun,Counts,Counts)

resultPlans :: [Layout] -> [Str] -> [DemandInfo] -> StrMap ResultPlan
resultPlans ls roots infos =
  let observe m g field =
        let joined = case smLookup g m of { Nothing -> field; Just k -> if field == k then k else -1 }
        in smInsert g joined m
      scan defs uses m [] = m
      scan defs uses m (s:ss) =
        let rest = scan defs uses
        in case s of
          SSet v (RCall g args) | productType ls (mvTy v) ->
            let need = case ss of
                  SSet dst (RField (OVar a) 0 k):_
                    | mvarEq v a && countOf defs v == 1 && countOf uses v == 1 &&
                      not (any (sameOperand (OVar dst)) args) -> k
                  _ -> -1
            in rest (observe m g need) ss
          _ -> rest (foldl rest m (nested s)) ss
      sites = foldl (\m (f,d,u) -> scan d u m (mfBody f)) smEmpty infos
      plan m (MFun name ps ty reg body,defs,_) = case ty of
        MData i | not (elemStr name roots) && productType ls ty ->
          case (lyCons (nth ls i), smLookup name sites) of
            ([(_,[a,b])],Just k) | k == 0 || k == 1 ->
              smInsert name (ResultPlan i k (if k == 0 then a else b) Nothing) m
            _ -> case returnFields i body of
              Just (pair:pairs) ->
                let choose k (x,y) = if k == 0 then x else y
                    keep k arg = smInsert name (ResultPlan i k (operandMTy (choose k pair)) arg) m
                    passed field (_,p) = countOf defs p == 1 &&
                      all (sameOperand (OVar p)) (map field (pair:pairs))
                in case filter (passed snd) (zipIdx ps) of
                  (j,_):_ -> keep 0 (Just j)
                  [] -> case filter (passed fst) (zipIdx ps) of
                    (j,_):_ -> keep 1 (Just j)
                    [] -> m
              _ -> m
        _ -> m
  in foldl plan smEmpty infos

narrowResults :: StrMap ResultPlan -> MFun -> MFun
narrowResults plans (MFun name ps ty region body) =
  let self = smLookup name plans
      outTy = case self of { Just (ResultPlan _ _ t _) -> t; _ -> ty }
      go [] = []
      go [SSet v (RCon i 0 [a,b]),SReturn (OVar r)] | mvarEq v r =
        case self of
          Just (ResultPlan j k _ _) | j == i -> [SReturn (if k == 0 then a else b)]
          _ -> [SSet v (RCon i 0 [a,b]),SReturn (OVar r)]
      -- A tail call or a returned argument may still produce the full
      -- pair. Expose the demanded projection here. The next sweep can
      -- narrow the callee only if all its other callers agree.
      go [s@(SReturn x@(OVar v))] = case self of
        Just (ResultPlan _ k t Nothing) ->
          let part = MVar (strAppend "dem_tail_" (mvName v)) t (localStorage t)
          in [SSet part (RField x 0 k),SReturn (OVar part)]
        _ -> [s]
      go (s@(SSet v (RCall g args)):ss) = case smLookup g plans of
        Just (ResultPlan i k t (Just arg)) ->
          let part = MVar (strConcat ["dem_ret_",g,"_",mvName v]) t (localStorage t)
              original = nth args arg
              fields = if k == 0 then [OVar part,original] else [original,OVar part]
          in SSet part (RCall g args) : SSet v (RCon i 0 fields) : go ss
        Just (ResultPlan _ _ _ Nothing) -> case ss of
          SSet dst (RField _ _ _):rest -> SSet dst (RCall g args) : go rest
          _ -> die "internal error: missing result projection"
        _ -> s : go ss
      go (s:ss) = s : go ss
  in MFun name ps outTy region (mapBlocks go body)

-- Project a small set of hot scalar fields across a private call boundary. Dropping an
-- unused product parameter never drops evaluation of its argument.
data ArgDemand = FullArg | IntArgs [Int]

narrowInputs :: [Layout] -> [Str] -> [DemandInfo] -> [MFun]
narrowInputs ls roots infos =
  let fields [] = []
      fields (s:ss) =
        let rest = fields ss
        in case s of
          SSet v (RField (OVar p) 0 k) | mtyEq (mvTy v) MInt -> (mvName p,k):rest
          _ -> concatMap fields (nested s) ++ rest
      candidate plans (MFun name ps _ _ body,defs,uses) =
        let projected = fields body
            decide p =
              if not (productType ls (mvTy p)) || countOf defs p /= 1 then FullArg
              else let indices = [k | (arg,k) <- projected, strEq arg (mvName p)]
                       keep seen k = if elem k seen then seen else k:seen
                       hot = foldl keep [] indices
                   in if length indices == countOf uses p && length hot <= 3
                      then IntArgs hot else FullArg
            choices = map decide ps
            full FullArg = True
            full _ = False
        in if elemStr name roots || all full choices then plans
           else smInsert name choices plans
      signatures = foldl candidate smEmpty infos
      apply (MFun name ps ty region body,_,_) =
        let param p k = MVar (strConcat ["dem_param_",showInt k,"_",mvName p]) MInt SParamVal
            changes = case smLookup name signatures of
              Just xs -> zip ps xs
              Nothing -> [(p,FullArg) | p <- ps]
            use (p,FullArg) = [p]
            use (p,IntArgs ks) = map (param p) ks
            replace [] = []
            replace (s@(SSet v (RField (OVar p) 0 k)):ss) =
              let matches (q,IntArgs ks) = elem k ks && mvarEq q p
                  matches _ = False
              in (if any matches changes then SSet v (RAtom (OVar (param p k))) else s) : replace ss
            replace (s@(SSet v (RCall g args)):ss) = case smLookup g signatures of
              Nothing -> s : replace ss
              Just wants ->
                let build (_,(arg,FullArg)) = ([],[arg])
                    build (j,(arg,IntArgs ks)) =
                      let tmp k = MVar (strConcat ["dem_get_",showInt j,"_",showInt k,"_",g,"_",mvName v]) MInt SReg
                      in ([SSet (tmp k) (RField arg 0 k) | k <- ks],map (OVar . tmp) ks)
                    parts = map build (zipIdx (zip args wants))
                in concatMap fst parts ++ (SSet v (RCall g (concatMap snd parts)) : replace ss)
            replace (s:ss) = s : replace ss
        in MFun name (concatMap use changes) ty region (mapBlocks replace body)
  in map apply infos

-- Equal ranges justify one induction variable. Match the simultaneous
-- back-edge copies explicitly. Only total integer work may be interleaved.
data Reduction = Reduction [MStmt] MStmt Operand MVar [MStmt]

intWork :: MStmt -> Bool
intWork (SSet dst (RPrim p args)) =
  mtyEq (mvTy dst) MInt && elemStr p ["+","-","*","neg","fast.andI","fast.orI","fast.xorI"] &&
  all (\x -> mtyEq (operandMTy x) MInt) args
intWork _ = False

reduction :: Str -> [Operand] -> MFun -> Maybe Reduction
reduction prefix args (MFun _ ps MInt _ body) =
  let rename (MVar n t st) = MVar (strAppend prefix n) t st
      distinct [] = True
      distinct (v:vs) = not (any (mvarEq v) vs) && distinct vs
      match (v,p) = sameOperand v (OVar p)
  in case renameBlock rename (\g -> g) body of
    [SSet i (RAtom start),SSet n (RAtom end),SSet a (RAtom init),
     SLoop [test@(SSet c (RPrim ">=" [i0,n0])),SIf (OVar guard) [SReturn (OVar out)] work]]
      | length args == 3 && all (mtyEq MInt . operandMTy) args &&
        all match (zip [start,end,init] (map rename ps)) &&
        mvarEq c guard && mvarEq out a && match (i0,i) && match (n0,n) ->
        case reverse work of
          SContinue:SSet z (RAtom (OVar z1)):SSet y (RAtom (OVar y1)):SSet x (RAtom (OVar x1)):
            SSet z2 (RAtom _):SSet y2 (RAtom bound):SSet x2 (RAtom (OVar step)):rev ->
              let arithmetic = reverse rev
                  vars = [v | SSet v _ <- arithmetic]
                  increment (SSet v (RPrim "+" [base,OInt 1])) = mvarEq v step && match (base,i)
                  increment _ = False
                  initial = zipWith (\v o -> SSet v (RAtom o)) [i,n,a] args
              in if all intWork arithmetic && any increment arithmetic && match (bound,n) &&
                    and [mvarEq x i,mvarEq y n,mvarEq z a,mvarEq x1 x2,mvarEq y1 y2,mvarEq z1 z2] &&
                    distinct ([i,n,a,c,x1,y1,z1] ++ vars)
                 then Just (Reduction initial test (OVar guard) a (reverse (tail (reverse work))))
                 else Nothing
          _ -> Nothing
    _ -> Nothing
reduction _ _ _ = Nothing

fuseReductions :: Bool -> StrMap MFun -> MFun -> MFun
fuseReductions fusion table orig@(MFun name ps ty reg body) =
  case body of
    [SSet a (RCall f [xs,p]),SSet b (RCall g [ys,q]),combine,SReturn x]
      | fusion && intWork combine && sameOperand xs ys && not (sameOperand (OVar a) q) ->
        case (smLookup f table,smLookup g table) of
          (Just left,Just right) -> fuseLists orig left right xs p q a b [combine,SReturn x]
          _ -> orig
    [SSet a (RCall f l@[s,n,_]),SSet b (RCall g r@[s1,n1,_]),combine,SReturn x]
      | intWork combine && sameOperand s s1 && sameOperand n n1 &&
        not (any (sameOperand (OVar a)) r) ->
        case (smLookup f table,smLookup g table) of
          (Just left,Just right) -> case (reduction "dem_left_" l left,reduction "dem_right_" r right) of
            (Just (Reduction first test cond u work),Just (Reduction second _ _ v more)) ->
              let done = [SSet a (RAtom (OVar u)),SSet b (RAtom (OVar v)),combine,SReturn x]
                  loop = SLoop [test,SIf cond done (work ++ more ++ [SContinue])]
              in MFun name ps ty reg (first ++ second ++ [loop])
            _ -> orig
          _ -> orig
    _ -> orig

-- A profile affects profitability only. Copy no nested control flow and
-- never use a count to infer a range, a branch outcome or a pure effect.
costInline :: [Str] -> [MFun] -> [MFun]
costInline hot fs =
  let leaf m (MFun g ps MInt _ body) =
        case reverse body of
          SReturn (OVar out):ops@(SSet last _ : _) | mvarEq last out &&
              length ops <= 8 && all intWork ops && all (mtyEq MInt . mvTy) ps ->
                smInsert g (ps,reverse ops) m
          _ -> m
      leaf m _ = m
      leaves = foldl leaf smEmpty fs
      sites m (SSet _ (RCall g _)) = smInsert g (case smLookup g m of { Just n -> n+1; _ -> 1 }) m
      sites m s = foldl (foldl sites) m (nested s)
      counts = foldl (\m f -> foldl sites m (mfBody f)) smEmpty fs
      rewrite (MFun name ps ty reg body) =
        let go fuel [] = []
            go fuel (s@(SSet v (RCall g args)):ss) = case smLookup g leaves of
              Just (params,ops) ->
                let size = length ops
                    frequency = case smLookup g counts of { Just n -> n; _ -> 1 }
                    literal (OInt _) = True
                    literal _ = False
                    budget = if elemStr g hot then 8 else if frequency == 1 || any literal args then 5 else 3
                    prefix = strConcat ["dem_in_",showInt fuel,"_"]
                    local (MVar n t st) = MVar (strAppend prefix n) t st
                    input (OVar x) = case lookup (mvName x) (zip (map mvName params) args) of
                      Just op -> op
                      Nothing -> OVar (local x)
                    input x = x
                    emit [SSet _ rhs] = [SSet v (mapInputs input rhs)]
                    emit (SSet dst rhs:rest) = SSet (local dst) (mapInputs input rhs) : emit rest
                    emit _ = die "invalid scalar inline plan"
                in if size <= budget && size <= fuel then emit ops ++ go (fuel-size) ss
                   else s : go fuel ss
              _ -> s : go fuel ss
            go fuel (s:ss) = s : go fuel ss
        in MFun name ps ty reg (go 32 body)
  in map rewrite fs

-- Collapse a private []/snoc chain to one fully initialized packed array.
-- With no capacity hint, the first four appends allocate arrays of 1,2,4
-- elements. Three 24-byte headers plus seven Ints cost 128 bytes. Keep the
-- outer reservation and allow no other allocations or cursor observers.
packedPrefixes :: StrMap MFun -> DemandInfo -> MFun
packedPrefixes table (original@(MFun name ps ty reg body),defs,uses) =
  let unique v = countOf defs v == 1
      once v = unique v && countOf uses v == 1
      direct g = case smLookup g table of
        Just (MFun _ [xs,x] _ _ [SSet result (RPrim "fast.listSnoc" [OInt 0,OVar a,OVar b]),SReturn (OVar r)]) ->
          mvarEq result r && mvarEq xs a && mvarEq x b
        _ -> False
      append (RCall g [OVar xs,x]) | direct g = Just (xs,x)
      append (RPrim "fast.listSnoc" [OInt 0,OVar xs,x]) = Just (xs,x)
      append _ = Nothing
      reader (SSet v (RPrim p (OVar a:_)))
        | elemStr p ["fast.packedAt","fast.packedAtKnown","fast.listSpan"] = mtyEq (mvTy v) MInt
      reader (SSet v (RCall g xs)) =
        mtyEq (mvTy v) MInt && case smLookup g table of
          Just (MFun _ _ _ _ [SReturn _]) -> True
          _ -> False
      reader s = intWork s
      install dst items =
        let fresh i = MVar (strConcat ["dem_list_",showInt i,"_",mvName dst]) (mvTy dst) SReg
            store (i,x) =
              let target = if i+1 == length items then dst else fresh (i+1)
              in SSet target (RPrim "fast.listPoke" [OVar (fresh i),OInt i,x])
        in SSet (fresh 0) (RPrim "fast.listAlloc" [OInt (length items)]) : map store (zipIdx items)
      scan prior values saved (s@(SSet v rhs):ss) = case append rhs of
        Just (base,x) | mvarEq prior base && once prior && unique v && length values < 4 &&
                        mtyEq (operandMTy x) MInt ->
          let next = values ++ [x]
          in if all reader ss then Just (reverse saved ++ install v next ++ ss)
             else scan v next saved ss
        _ -> if intWork s && unique v then scan prior values (s:saved) ss else Nothing
      scan _ _ _ _ = Nothing
      narrow s@(SRegion (OInt cap) dest (SSet empty (RConstCell _ 0):ss))
        | cap >= 128 && mtyEq (mvTy dest) MInt && length ss <= 48 =
          case scan empty [] [] ss of
            Just steps -> SRegion (OInt cap) dest steps
            _ -> s
      narrow s = s
      -- Expose the final append slot to the emitter. Only an exact
      -- forwarding wrapper may disappear, with the same operands and
      -- evaluation order. Recheck liveness after all later MIR passes.
      expose (s@(SSet v (RCon _ _ _)):SSet dst (RCall g [OVar xs,OVar x]):ss)
        | direct g && mvarEq v x && once v =
          s : SSet dst (RPrim "fast.listSnoc" [OInt 0,OVar xs,OVar x]) : expose ss
      expose (s:ss) = s : expose ss
      expose [] = []
  in MFun name ps ty reg (mapBlocks (expose . map narrow) body)

-- A strict fold over an immutable list. Keep the first traversal's tag
-- checks, head/tail projections and trap. The second may contribute only
-- total Int arithmetic on the same head and its own private accumulator.
data ListFold = ListFold MVar MVar MVar MVar MVar MVar [MStmt] Operand Str

listFoldPlan :: Str -> MFun -> Maybe ListFold
listFoldPlan prefix (MFun _ [input@(MVar _ (MList _) _),initial] MInt _ body) =
  let rename (MVar n t st) = MVar (strAppend prefix n) t st
      allowed vars (OVar v) = any (mvarEq v) vars
      allowed _ (OInt _) = True
      allowed _ _ = False
      valid vars [] out = allowed vars out
      valid vars (s@(SSet v rhs):ss) out =
        intWork s && not (any (mvarEq v) vars) && all (allowed vars) (rhsOperands rhs) &&
        valid (v:vars) ss out
      valid _ _ _ = False
  in case renameBlock rename (\n -> n) body of
    [SSet xs (RAtom (OVar src)),SSet acc (RAtom (OVar start)),
     SLoop [SSet t (RTag (OVar a)),SSwitch (OVar k) [(0,[SReturn (OVar result)])]
      [SSet u (RTag (OVar b)),SSwitch (OVar j) [(1,
       SSet x (RField (OVar c) 1 0):SSet rest (RField (OVar d) 1 1):work)] [STrap msg]]]]
      | mvarEq (rename input) src && mvarEq (rename initial) start &&
        mvarEq t k && mvarEq u j && mvarEq result acc && mtyEq (mvTy x) MInt &&
        all (mvarEq xs) [a,b,c,d] ->
        case reverse work of
          SContinue:SSet acc1 (RAtom (OVar p)):SSet xs1 (RAtom (OVar q)):
            SSet p1 (RAtom out):SSet q1 (RAtom (OVar next)):rev
            | mvarEq acc acc1 && mvarEq xs xs1 && mvarEq p p1 && mvarEq q q1 &&
              mvarEq rest next && valid [acc,x] (reverse rev) out ->
              Just (ListFold xs acc x rest t u (reverse rev) out msg)
          _ -> Nothing
    _ -> Nothing
listFoldPlan _ _ = Nothing

fuseLists :: MFun -> MFun -> MFun -> Operand -> Operand -> Operand -> MVar -> MVar -> [MStmt] -> MFun
fuseLists orig@(MFun name ps ty reg _) left right input p q a b finish =
  case (listFoldPlan "dem_l_" left,listFoldPlan "dem_r_" right) of
    (Just (ListFold xs l x rest t u step i trap), Just (ListFold _ r y _ _ _ more j _)) ->
      let bind v val = SSet v (RAtom val)
          setup = [bind xs input,bind l p,bind r q]
          done = bind a (OVar l):bind b (OVar r):finish
          enter = [SSet x (RField (OVar xs) 1 0),SSet rest (RField (OVar xs) 1 1),bind y (OVar x)]
          work = enter ++ step ++ more ++ [bind l i,bind r j,bind xs (OVar rest),SContinue]
          check = [SSet u (RTag (OVar xs)),SSwitch (OVar u) [(1,work)] [STrap trap]]
      in MFun name ps ty reg (setup ++ [SLoop [SSet t (RTag (OVar xs)),SSwitch (OVar t) [(0,done)] check]])
    _ -> orig

-- Pack private, unnested by-value products. For at most eight fields,
-- gathering Bool fields into one run avoids a separate eight-byte group
-- per flag run on FastHs's 64-bit targets. All accesses are remapped.
compactProducts :: MProg -> MProg
compactProducts prog@(MProg ls fs root exports) =
  let word MInt = True
      word MBool = True
      word _ = False
      runs (MBool:MInt:ts) = any (mtyEq MBool) ts
      runs (_:ts) = runs ts
      runs [] = False
      select (i,Layout _ [(_,ts)] False)
        | length ts <= 8 && all word ts && runs ts =
          let indices t = [k | (k,u) <- zipIdx ts, mtyEq t u]
          in [(i,indices MInt ++ indices MBool)]
      select _ = []
      types = concatMap (concatMap snd . lyCons) ls
      functions = foldl (\m f -> smInsert (mfName f) () m) smEmpty fs
      contains i (MRef t) = contains i t
      contains i t = mtyEq (MData i) t
      escapes i s =
        let mentions v rhs = contains i (mvTy v) || any (contains i . operandMTy) (rhsOperands rhs)
        in case s of
          SSet v rhs@(RPrim _ _) -> mentions v rhs
          SSet v rhs@(RCall g _) -> not (smMember g functions) && mentions v rhs
          SSet v rhs@(RParallel _ _ _ _ _) -> mentions v rhs
          _ -> any (any (escapes i)) (nested s)
      private (i,_) = null exports && not (any (contains i) types) &&
        not (any (any (escapes i) . mfBody) fs)
      plans = filter private (concatMap select (zipIdx ls))
      permute i xs = case lookup i plans of
        Just order -> map (nth xs) order
        Nothing -> xs
      layout (i,Layout name [(con,ts)] False) = Layout name [(con,permute i ts)] False
      layout (_,ly) = ly
      change (SSet v (RCon i 0 xs)) = SSet v (RCon i 0 (permute i xs))
      change s@(SSet v (RField x 0 k)) = case operandMTy x of
        MData i -> case lookup i plans of
          Just order -> case [j | (j,n) <- zipIdx order, n == k] of
            [j] -> SSet v (RField x 0 j)
            _ -> die "invalid product permutation"
          _ -> s
        _ -> s
      change s = s
      apply (MFun n ps t r ss) = MFun n ps t r (mapBlocks (map change) ss)
  in if null plans then prog else MProg (map layout (zipIdx ls)) (map apply fs) root exports
