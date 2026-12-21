module Fhs.MirAlgebra where
import Fhs.Util
import Fhs.StrMap
import Fhs.Types
import Fhs.Mir
import Fhs.MirFunctions (sameOperand, equivalent)

-- All arithmetic in this module is in Z/(2^64). Recognize the complete
-- instruction stream, even unused definitions. No reassociation of partial
-- operations, allocation, floating-point results or arbitrary callees.
data Form = Linear Int Int Int | Previous Int
data Context = Plain | Recursive Str MVar | Period Int Int
type Bindings = [(Str,Form)]

readForm :: Bindings -> Operand -> Maybe Form
readForm _ (OInt k) = Just (Linear 0 0 k)
readForm env (OVar v) = lookupStr (mvName v) env
readForm _ _ = Nothing

binary :: Context -> Str -> Form -> Form -> Maybe Form
binary ctx op (Linear x y c) (Linear u v d)
  | strEq op "+" = Just (Linear (x+u) (y+v) (c+d))
  | strEq op "-" = Just (Linear (x-u) (y-v) (c-d))
  | strEq op "*" && ((x == 0 && y == 0) || (u == 0 && v == 0)) =
      Just (Linear (x*d+u*c) (y*d+v*c) (c*d))
  | strEq op "rem" && x == 1 && y == 0 && c == 0 && u == 0 && v == 0 =
      case ctx of
        Period period residue | d == period -> Just (Linear 0 0 residue)
        _ -> Nothing
binary _ _ _ _ = Nothing

evaluate :: Context -> Bindings -> MRhs -> Maybe Form
evaluate _ env (RAtom x) = readForm env x
evaluate (Recursive _ n) _ (RPrim op [OVar p,OInt d])
  | strEq op "-" && mvarEq n p && (d == 1 || d == 2) = Just (Previous d)
evaluate (Recursive name _) env (RCall target [x]) | strEq name target =
  case readForm env x of
    Just (Previous 1) -> Just (Linear 0 1 0)
    Just (Previous 2) -> Just (Linear 1 0 0)
    _ -> Nothing
evaluate ctx env (RPrim op [x,y]) =
  case (readForm env x, readForm env y) of
    (Just a,Just b) -> binary ctx op a b
    _ -> Nothing
evaluate ctx env (RPrim op [x]) | strEq op "neg" = evaluate ctx env (RPrim "-" [OInt 0,x])
evaluate _ _ _ = Nothing

-- Stop at the first unrecognized instruction. Every caller checks the
-- complete suffix against an exact control-flow pattern before rewriting.
scan :: Context -> Bindings -> [MStmt] -> (Bindings,[MStmt])
scan ctx env body@(SSet v rhs:rest) =
  case evaluate ctx env rhs of
    Just value -> scan ctx ((mvName v,value):env) rest
    Nothing -> (env,body)
scan _ env body = (env,body)

local :: Str -> MVar
local label = MVar (strAppend "alg_" label) MInt SReg

flag :: Str -> MVar
flag label = MVar (strAppend "alg_" label) MBool SReg

val :: Str -> Operand
val label = OVar (local label)

assign :: Str -> Operand -> MStmt
assign label value = SSet (local label) (RAtom value)

calc :: Str -> Str -> Operand -> Operand -> MStmt
calc label op x y = SSet (local label) (RPrim op [x,y])

test :: Str -> Str -> Operand -> Operand -> MStmt
test label op x y = SSet (flag label) (RPrim op [x,y])

choose :: Str -> Str -> Operand -> Operand -> MStmt
choose label cond yes no = SSet (local label) (RPrim "fast.selectInt" [OVar (flag cond),yes,no])

-- T(x,y) = (y, a*x + b*y + c). Keep both rows of the affine map,
-- consuming one unsigned exponent bit at a time. Each iteration first
-- snapshots all outputs, then replaces T by T composed with itself.
powerBody :: MVar -> Int -> Int -> Int -> Int -> Int -> [MStmt]
powerBody n x y a b c =
  let dot dest p q u v =
        let l = strAppend dest "_l"
            r = strAppend dest "_r"
        in [calc l "*" (val p) (val u), calc r "*" (val q) (val v),
            calc dest "+" (val l) (val r)]
      affine dest p q u v bias =
        let d = strAppend dest "_d"
        in dot d p q u v ++ [calc dest "+" (val d) (val bias)]
      row p q s dest =
        affine dest p q "x" "y" s ++
        dot (strAppend p "2") p q "a" "d" ++ dot (strAppend q "2") p q "b" "e" ++
        affine (strAppend s "2") p q "c" "f" s
      advance = row "a" "b" "c" "nextX" ++ row "d" "e" "f" "nextY" ++
        [calc "low" "fast.andI" (val "n") (OInt 1),
         test "odd" "==" (val "low") (OInt 1),
         choose "x" "odd" (val "nextX") (val "x"),
         choose "y" "odd" (val "nextY") (val "y"),
         calc "n" "fast.shrI" (val "n") (OInt 1)] ++
        map (\p -> assign p (val (strAppend p "2"))) ["a","b","c","d","e","f"] ++ [SContinue]
  in [assign "n" (OVar n),assign "x" (OInt x),assign "y" (OInt y),
      assign "a" (OInt 0),assign "b" (OInt 1),assign "c" (OInt 0),
      assign "d" (OInt a),assign "e" (OInt b),assign "f" (OInt c),
      SLoop [test "done" "==" (val "n") (OInt 0),
             SIf (OVar (flag "done")) [SReturn (val "x")] advance]]

-- For zero bias the companion matrix satisfies T^2 = a*I + b*T.
-- Keep T^prefix = u*I + v*T. Append a bit by squaring in this basis and
-- multiplying by T only for a set bit. ctlz(0) = 64 skips the loop.
doubleBody :: MVar -> Int -> Int -> Int -> Int -> [MStmt]
doubleBody n x y a b =
  let done = [calc "ux" "*" (val "u") (OInt x),calc "vy" "*" (val "v") (OInt y),
              calc "result" "+" (val "ux") (val "vy"),SReturn (val "result")]
      advance = [calc "uu" "*" (val "u") (val "u"),
                 calc "vv" "*" (val "v") (val "v"),
                 calc "avv" "*" (OInt a) (val "vv"),
                 calc "evenU" "+" (val "uu") (val "avv"),
                 calc "twice" "+" (val "u") (val "u"),
                 calc "bv" "*" (OInt b) (val "v"),
                 calc "sum" "+" (val "twice") (val "bv"),
                 calc "evenV" "*" (val "v") (val "sum"),
                 calc "oddU" "*" (OInt a) (val "evenV"),
                 calc "bv2" "*" (OInt b) (val "evenV"),
                 calc "oddV" "+" (val "evenU") (val "bv2"),
                 calc "shifted" "fast.shrI" (OVar n) (val "bit"),
                 calc "low" "fast.andI" (val "shifted") (OInt 1),
                 test "odd" "==" (val "low") (OInt 1),
                 choose "u" "odd" (val "oddU") (val "evenU"),
                 choose "v" "odd" (val "oddV") (val "evenV"),
                 calc "bit" "-" (val "bit") (OInt 1),SContinue]
  in [SSet (local "zeros") (RPrim "fast.ctlz" [OVar n]),
      calc "bit" "-" (OInt 63) (val "zeros"),
      assign "u" (OInt 1),assign "v" (OInt 0),
      SLoop [test "done" "<" (val "bit") (OInt 0),SIf (OVar (flag "done")) done advance]]

recurrence :: Bool -> Bool -> Str -> MVar -> [MStmt] -> Maybe [MStmt]
recurrence general doubling name n body =
  let solve x y step | length step > 32 = Nothing
      solve x y step =
        case scan (Recursive name n) [] step of
          (env,[SReturn result]) ->
            case readForm env result of
              Just (Linear a b 0) | a /= 0 && b /= 0 && doubling -> Just (doubleBody n x y a b)
              Just (Linear a b c) | a /= 0 && b /= 0 && general -> Just (powerBody n x y a b c)
              _ -> Nothing
          _ -> Nothing
  in case body of
    [SSet p (RPrim eq [OVar i,OInt 0]),SIf (OVar p1) [SReturn (OInt x)]
      [SSet q (RPrim eq1 [OVar j,OInt 1]),SIf (OVar q1) [SReturn (OInt y)] step]]
      | strEq eq "==" && strEq eq1 "==" && mvarEq i n && mvarEq j n &&
        mvarEq p p1 && mvarEq q q1 -> solve x y step
    [check@(SSet p (RPrim cmp [OVar i,OInt k])),SIf (OVar q) [SReturn (OVar r)] step]
      | mvarEq i n && mvarEq r n && mvarEq p q &&
        ((strEq cmp "<=" && k == 1) || (strEq cmp "<" && k == 2)) ->
          case solve 0 1 step of
            Just fast -> Just [check,SIf (OVar q) [SReturn (OVar r)] fast]
            Nothing -> Nothing
    _ -> Nothing

-- The increment in each residue class must be affine in i and independent
-- of acc. The loop must consume exactly one index and retain no other state.
periodCoefficients :: MVar -> MVar -> Int -> [MStmt] -> Maybe (Int,Int)
periodCoefficients i acc period body =
  let start = [(mvName i,Linear 1 0 0),(mvName acc,Linear 0 1 0)]
      collect j total slope =
        if j > period then Just (total,slope)
        else case scan (Period period (rem j period)) start body of
          (env,[SContinue]) ->
            case (lookupStr (mvName i) env,lookupStr (mvName acc) env) of
              (Just (Linear 1 0 (-1)),Just (Linear a 1 b)) ->
                collect (j+1) (total+a*j+b) (slope+period*a)
              _ -> Nothing
          _ -> Nothing
  in collect 1 0 0

-- q whole periods contribute q*total + slope*q*(q-1)/2. Halve the
-- even factor BEFORE multiplication, never a wrapped product. Continue
-- with the original loop for the residue, or all steps on negative input.
countdown :: MVar -> MVar -> [MStmt] -> Maybe [MStmt]
countdown n seed
  [initI@(SSet i (RAtom (OVar start))),SSet acc (RAtom (OVar initial)),
   SLoop [SSet cond (RPrim cmp [OVar index,OInt 0]),
          SIf (OVar check) done@[SReturn (OVar result)] step]]
  | mvarEq start n && mvarEq initial seed && mvarEq index i && mvarEq result acc &&
    not (mvarEq i acc) && mvarEq cond check && elemStr cmp ["==","<="] && length step <= 32 =
    let modulus (SSet _ (RPrim op [_,OInt d]):_) | strEq op "rem" = d
        modulus (_:ss) = modulus ss
        modulus [] = 1
        period = modulus step
    in if period < 1 || period > 64 then Nothing
       else case periodCoefficients i acc period step of
         Nothing -> Nothing
         Just (total,slope) ->
           Just [initI,test "positive" ">" (OVar n) (OInt 0),
                 choose "count" "positive" (OVar n) (OInt 0),
                 calc "q" "quot" (val "count") (OInt period),
                 calc "stop" "*" (val "q") (OInt period),
                 calc "half" "fast.shrI" (val "q") (OInt 1),
                 calc "bit" "fast.andI" (val "q") (OInt 1),
                 calc "prev" "-" (val "q") (OInt 1),
                 calc "pair" "+" (val "prev") (val "bit"),
                 calc "tri" "*" (val "half") (val "pair"),
                 calc "base" "*" (val "q") (OInt total),
                 calc "delta" "*" (val "tri") (OInt slope),
                 calc "sum" "+" (val "base") (val "delta"),
                 SSet acc (RPrim "+" [OVar seed,val "sum"]),
                 SLoop [SSet cond (RPrim cmp [OVar i,val "stop"]),SIf (OVar check) done step]]
countdown _ _ _ = Nothing

-- For a power-of-two modulus, testing a wrapped value for divisibility
-- depends only on its low bits, including when the mapped value is negative.
-- A successful predicate describes one residue class or its complement.
data Gate = Every | Never | Hit Int Int Bool

residueGate :: Int -> Int -> Int -> Bool -> Gate
residueGate a b m invert =
  let reduce p = if p > 1 && andI (a * (quot p 2)) (m-1) == 0 then reduce (quot p 2) else p
      period = reduce m
      find r = if r == period then (if invert then Every else Never)
               else if andI (a*r+b) (m-1) == 0 then
                 (if period == 1 then (if invert then Never else Every) else Hit period r invert)
               else find (r+1)
  in find 0

filtered :: StrMap MFun -> Bindings -> Str -> [Operand] -> Maybe (Int,Int,Gate)
filtered table env fn args =
  case smLookup fn table of
    Just (MFun _ params MInt _
      [SSet t (RPrim op [OVar input,OInt k]),SSet c (RPrim cmp [OVar residue,OInt 0]),
       SIf (OVar cond) [SSet dst (RPrim plus [u,v]),SReturn (OVar yes)] [SReturn (OVar acc)]])
      | length params == 2 && mvarEq t residue && mvarEq c cond && mvarEq dst yes &&
        not (mvarEq input acc) && strEq plus "+" && elemStr cmp ["==","/="] &&
        elemStr op ["rem","fast.andI"] &&
        ((sameOperand u (OVar acc) && sameOperand v (OVar input)) ||
         (sameOperand v (OVar acc) && sameOperand u (OVar input))) ->
        let m = if strEq op "rem" then k else k+1
            values = [(mvName p,readForm env x) | (p,x) <- zip params args]
        in case (lookupStr (mvName input) values,lookupStr (mvName acc) values) of
          (Just (Just (Linear a 0 b)),Just (Just (Linear 0 1 0)))
            | m >= 1 && m <= 64 && andI m (m-1) == 0 -> Just (a,b,residueGate a b m (strEq cmp "/="))
          _ -> Nothing
    _ -> Nothing

-- D is the unsigned inclusive distance, not a signed trip count. For a
-- full 2^64-element interval D+1 wraps to zero. Factor D*(D+1)/2 using
-- D itself so its high bit survives. For period >= 2 the stride is even.
rangeSum :: Operand -> Operand -> Operand -> Int -> Int -> Gate -> [MStmt]
rangeSum lo hi initial a b gate =
  let whole = [calc "count" "+" (val "dist") (OInt 1),
               calc "bit" "fast.andI" (val "dist") (OInt 1),
               calc "half" "fast.shrI" (val "dist") (OInt 1),
               calc "left" "+" (val "half") (val "bit"),
               calc "right" "-" (val "count") (val "bit"),
               calc "tri" "*" (val "left") (val "right"),
               calc "from" "*" (val "count") lo,
               calc "indices" "+" (val "from") (val "tri"),
               calc "linear" "*" (val "indices") (OInt a),
               calc "constant" "*" (val "count") (OInt b),
               calc "whole" "+" (val "linear") (val "constant")]
      log2 k = if k == 1 then 0 else 1 + log2 (quot k 2)
      hits p r = [calc "diff" "-" (OInt r) lo,
                  calc "offset" "fast.andI" (val "diff") (OInt (p-1)),
                  calc "first" "+" lo (val "offset"),
                  calc "tail" "fast.andI" (val "dist") (OInt (p-1)),
                  test "more" ">=" (val "tail") (val "offset"),
                  choose "extra" "more" (OInt 1) (OInt 0),
                  calc "groups" "fast.shrI" (val "dist") (OInt (log2 p)),
                  calc "k" "+" (val "groups") (val "extra"),
                  calc "km1" "-" (val "k") (OInt 1),
                  calc "shift" "*" (val "km1") (OInt (quot p 2)),
                  calc "mean" "+" (val "first") (val "shift"),
                  calc "term" "*" (val "mean") (OInt a),
                  calc "mapped" "+" (val "term") (OInt b),
                  calc "hits" "*" (val "k") (val "mapped")]
      finish label = [calc "sum" "+" initial (val label),SReturn (val "sum")]
  in calc "dist" "-" hi lo : (case gate of
       Every -> whole ++ finish "whole"
       Never -> [SReturn initial]
       Hit p r False -> hits p r ++ finish "hits"
       Hit p r True -> whole ++ hits p r ++
                       [calc "rest" "-" (val "whole") (val "hits")] ++ finish "rest")

-- Check the full back edge, including the simultaneous TCO moves. The
-- bound, current index and accumulator must be three independent cells.
rangeLoop :: StrMap MFun -> [MStmt] -> Maybe [MStmt]
rangeLoop table
  [SSet end (RAtom (OVar bound)),SSet i (RAtom (OVar start)),SSet acc (RAtom (OVar initial)),SLoop body]
  | length body <= 32 && all (\v -> storageEq (mvSt v) SParamVal) [bound,start,initial] &&
    length (nubStr (map mvName [end,i,acc])) == 3 =
    let inputs = [(mvName i,Linear 1 0 0),(mvName acc,Linear 0 1 0)]
        (env,tail0) = scan Plain inputs body
        plan = case tail0 of
          SSet dst (RCall fn args):rest -> (OVar dst,filtered table env fn args,rest)
          [_,SIf _ [SReturn result] _] ->
            case readForm env result of
              Just (Linear a 1 b) -> (result,Just (a,b,Every),tail0)
              _ -> (OUnit,Nothing,[])
          _ -> (OUnit,Nothing,[])
        (sumOp,rule,tail1) = plan
        -- Every prefix definition has a fresh local. In particular no
        -- definition may overwrite an induction variable or the limit.
        fresh = [mvName v | SSet v _ <- body] ++ [mvName v | SSet v _ <- continuation]
        continuation = case tail1 of { [_,SIf _ _ more] -> take 4 more; _ -> [] }
        names = map mvName [end,i,acc] ++ fresh
    in case (rule,tail1) of
      (Just (a,b,gate),
       [SSet cond (RPrim eq [OVar curr,OVar stop]),SIf (OVar c) [SReturn result]
         [SSet next (RPrim step [OVar old,OInt 1]),
          SSet t0 (RAtom (OVar oldEnd)),SSet t1 (RAtom (OVar newI)),SSet t2 (RAtom value),
          SSet end1 (RAtom (OVar v0)),SSet i1 (RAtom (OVar v1)),SSet acc1 (RAtom (OVar v2)),SContinue]])
        | strEq eq "==" && mvarEq c cond && mvarEq curr i && mvarEq stop end &&
          mvarEq old i && mvarEq oldEnd end && mvarEq newI next && mvarEq end1 end &&
          mvarEq i1 i && mvarEq acc1 acc && mvarEq t0 v0 && mvarEq t1 v1 && mvarEq t2 v2 &&
          sameOperand result sumOp && sameOperand value sumOp && elemStr step ["+","-"] &&
          length (nubStr names) == length names ->
            let (lo,hi) = if strEq step "+" then (start,bound) else (bound,start)
            in Just (rangeSum (OVar lo) (OVar hi) (OVar initial) a b gate)
      _ -> Nothing
rangeLoop _ _ = Nothing

-- Prove that the complete map is (a*i+b) rem p. The affine prefix is
-- evaluated in the wrapping ring. Only the final dividend has to fit as
-- a nonnegative signed integer for the period argument to hold.
residueMap :: MVar -> [MStmt] -> Maybe (Int,Int)
residueMap i body =
  case scan Plain [(mvName i,Linear 1 0 0)] body of
    (env,[SSet r (RPrim "rem" [x,OInt p]),SReturn (OVar ret)])
      | mvarEq r ret && p > 0 && p <= quot maxBound 2 ->
        case readForm env x of
          Just (Linear a 0 b) | a >= 0 && b >= 0 ->
            let limit = if a == 0 then maxBound-1 else min (maxBound-1) (quot (maxBound-b) a)
            in Just (p,limit)
          _ -> Nothing
    _ -> Nothing

-- After the residue is computed, every predicate and term must depend
-- only on that residue and constants. Each path must translate the seed
-- by a fixed amount. No discarded calls, reads, partial operations or
-- second uses of the accumulator are permitted.
periodicStep :: StrMap MFun -> Str -> Maybe (Int,Int)
periodicStep table name =
  case smLookup name table of
    Just (MFun _ [s,i] MInt _ (SSet x (RCall source [OVar input]):work))
      | mvarEq input i && not (mvarEq s i) && not (mvarEq s x) ->
        let known vs (OVar v) = any (mvarEq v) vs
            known _ (OInt _) = True
            known _ _ = False
            pureOp op = elemStr op ["+","-","*","fast.andI","fast.orI","fast.xorI",
                                    "==","/=","<","<=",">",">="]
            valid vs [SReturn (OVar v)] = mvarEq v s
            valid vs [SIf (OVar c) yes no] = any (mvarEq c) vs && valid vs yes && valid vs no
            valid vs (SSet v (RPrim op [a,b]):rest)
              | known vs a && known vs b && pureOp op && not (mvarEq s v) = valid (v:vs) rest
              | otherwise = case rest of
                  [SReturn (OVar out)] -> mvarEq out v &&
                    ((sameOperand a (OVar s) && known vs b && elemStr op ["+","-"]) ||
                     (sameOperand b (OVar s) && known vs a && strEq op "+"))
                  _ -> False
            valid _ _ = False
        in case smLookup source table of
          Just (MFun _ [j] MInt _ body) | mtyEq (mvTy j) MInt && valid [x] work -> residueMap j body
          _ -> Nothing
    _ -> Nothing

-- For N = q*p+r, sample a single period starting at lo, remembering
-- its prefix of length r. The seed is added exactly once, even when
-- the per-period sum or its product with q wraps. Keep the original
-- loop for short ranges, negative indices and possible dividend wrap.
periodicRange :: StrMap MFun -> [MStmt] -> Maybe [MStmt]
periodicRange table original@
  [SSet end (RAtom (OVar hi)),SSet i (RAtom (OVar lo)),SSet acc (RAtom (OVar seed)),
   SLoop [SSet out (RCall fn [OVar s,OVar j]),SSet stop (RPrim "==" [OVar k,OVar bound]),
          SIf (OVar c) [SReturn (OVar result)] (SSet inc (RPrim "+" [OVar prev,OInt 1]):rest)]]
  | all (\v -> storageEq (mvSt v) SParamVal) [lo,hi,seed] &&
    length (nubStr (map mvName [end,i,acc,out,stop,inc])) == 6 &&
    all (mvarEq i) [j,k,prev] && mvarEq s acc && mvarEq end bound &&
    mvarEq c stop && mvarEq out result &&
    equivalent rest (fst (emitTailContinue [end,i,acc] (map OVar [end,inc,out]) 0)) =
      case periodicStep table fn of
        Nothing -> Nothing
        Just (p,limit) ->
          let period = OInt p
              step = [test "snapshot" "==" (val "pos") (val "remain"),
                      choose "prefix" "snapshot" (val "total") (val "prefix"),
                      calc "index" "+" (OVar lo) (val "pos"),
                      SSet (local "total") (RCall fn [val "total",val "index"]),
                      calc "pos" "+" (val "pos") (OInt 1),SContinue]
              finish = [calc "cycles" "*" (val "total") (val "repeats"),
                        calc "sum" "+" (val "cycles") (val "prefix"),
                        calc "result" "+" (OVar seed) (val "sum"),SReturn (val "result")]
              fast = [calc "count" "+" (val "distance") (OInt 1),
                      calc "repeats" "quot" (val "count") period,
                      calc "remain" "rem" (val "count") period,
                      assign "pos" (OInt 0),assign "total" (OInt 0),assign "prefix" (OInt 0),
                      SLoop [test "done" "==" (val "pos") period,SIf (OVar (flag "done")) finish step]]
          in Just [test "nonnegative" ">=" (OVar lo) (OInt 0),
                   test "fits" "fast.ule" (OVar hi) (OInt limit),
                   calc "distance" "-" (OVar hi) (OVar lo),
                   choose "span" "nonnegative" (val "distance") (OInt 0),
                   choose "safe" "fits" (val "span") (OInt 0),
                   test "periods" ">=" (val "safe") (OInt (2*p-1)),
                   SIf (OVar (flag "periods")) fast original]
periodicRange _ _ = Nothing

-- A rectangular candidate must have exactly one induction variable,
-- one reduction variable and unchanged captures. Check *all* simultaneous
-- back-edge copies before discarding them, including apparently dead ones.
data RectLoop = RectLoop [MVar] MVar MVar Operand Str [MStmt] Operand

rectOperand :: [MVar] -> Operand -> Bool
rectOperand _ (OInt _) = True
rectOperand vs (OVar v) = any (mvarEq v) vs
rectOperand _ _ = False

rectLoop :: MFun -> Maybe RectLoop
rectLoop = rectLoopWith False

rectLoopWith :: Bool -> MFun -> Maybe RectLoop
rectLoopWith views (MFun _ ps ret _ body) =
  let n = length ps
      valid v = case mvTy v of { MInt -> True; MList _ -> views; _ -> False }
      vars = [v | SSet v (RAtom (OVar p)) <- take n body]
      initOK (p,SSet _ (RAtom (OVar q))) = mvarEq p q
      initOK _ = False
      restore (v,(tmp,SSet dst (RAtom (OVar src)))) = mvarEq v dst && mvarEq tmp src
      restore _ = False
      check caps i acc bound cond incOp step =
        let count = length step - (2*n+1)
            work = take count step
            saves = take n (drop count step)
            tmp = [v | SSet v (RAtom _) <- saves]
            args = [a | SSet _ (RAtom a) <- saves]
            moves = take n (drop (count+n) step)
            fresh = ps ++ vars ++ [cond] ++ tmp ++ [v | SSet v _ <- work]
            names = map mvName fresh
            increment inc (SSet next (RPrim op [OVar old,OInt 1])) =
              strEq op incOp && mvarEq i old && mvarEq next inc
            increment _ _ = False
        in case (reverse args,drop (count+2*n) step) of
          (result:OVar inc:_,[SContinue])
            | length (filter (increment inc) work) == 1 && length tmp == n &&
              all (\(v,o) -> sameOperand (OVar v) o) (zip caps args) &&
              all restore (zip vars (zip tmp moves)) &&
              length names == length (nubStr names) && not (any (strStartsWith "alg_") names) ->
                Just (RectLoop caps i acc bound incOp (filter (\s -> not (increment inc s)) work) result)
          _ -> Nothing
      guardLoop caps i acc end p cmp curr q yes no =
        let (done,step) = if elemStr cmp [">=","<="] then (yes,no) else (no,yes)
            inc = if elemStr cmp [">=","<"] then "+" else "-"
        in case done of
          [SReturn (OVar a)] | elemStr cmp [">=","<","<=",">"] && mvarEq i curr && mvarEq p q &&
                               mvarEq a acc && rectOperand caps end -> check caps i acc end p inc step
          _ -> Nothing
  in if n < 2 || n > 16 || length body /= n+1 || not (mtyEq ret (mvTy (last ps))) ||
        not (all valid (init ps)) || not (mtyEq (mvTy (last (init ps))) MInt) || not (all initOK (zip ps body)) then Nothing
     else case (reverse vars,drop n body) of
       (acc:i:rev,[SLoop [SSet p (RPrim cmp [OVar curr,end]),SIf (OVar q) yes no]]) ->
         guardLoop (reverse rev) i acc end p cmp curr q yes no
       _ -> Nothing

-- A lane is one outer iteration. The two flags on each definition
-- track dependence on the row and column indices respectively. Reject
-- even unused effects and any read of the reduction before its last op.
type RectOp = (MVar,Str,Operand,Operand,Bool,Bool)

rectCell :: MVar -> RectLoop -> Maybe ([RectOp],Str,Int,Operand)
rectCell row (RectLoop caps j acc bound _ ops result) =
  let has vs (OVar v) = any (mvarEq v) vs
      has _ _ = False
      build known rows cols rev [SSet dst (RPrim op [x,y])] =
        let value = if sameOperand x (OVar acc) then y else x
            units = [("+",0),("*",1),("fast.orI",0),("fast.xorI",0),("fast.andI",(-1))]
        in case lookupStr op units of
          Just unit | sameOperand result (OVar dst) && (has [acc] x || has [acc] y) &&
                      rectOperand known value && has rows value && has cols value ->
            Just (reverse rev,op,unit,value)
          _ -> Nothing
      build known rows cols rev (SSet dst (RPrim op [x,y]):rest)
        | elemStr op ["+","-","*","fast.orI","fast.xorI","fast.andI"] &&
          rectOperand known x && rectOperand known y =
            let r = has rows x || has rows y
                c = has cols x || has cols y
            in build (dst:known) (if r then dst:rows else rows) (if c then dst:cols else cols)
                     ((dst,op,x,y,r,c):rev) rest
      build _ _ _ _ _ = Nothing
  in if has [row] bound || length ops > 13 then Nothing else build (j:caps) [row] [j] [] ops

-- Interchange the row lane and the column loop. Column-only operations
-- are shared by the lanes. Row-only operations run once in the preheader.
-- Each lane folds independently and only lane zero receives the seed.
rectWorker :: Str -> Int -> Str -> MFun -> RectLoop -> MVar -> [RectOp] -> Str -> Int -> Operand -> MFun
rectWorker name width move fn (RectLoop _ j acc end advance _ _) row ops op unit value =
  let lanes = [0..width-1]
      lane key k = strConcat ["tile_",key,"_",showInt k]
      index k = lane "i" k
      partial k = if k == 0 then acc else local (lane "acc" k)
      var k v = local (lane (strAppend "expr_" (mvName v)) k)
      use k a@(OVar v) | mvarEq v row = if k == 0 then a else val (index k)
      use k a@(OVar v) = case [r | (w,_,_,_,r,_) <- ops,mvarEq w v] of
        r:_ -> OVar (var (if r then k else 0) v)
        _ -> a
      use _ a = a
      emit (v,p,x,y,r,_) =
        [SSet (var k v) (RPrim p [use k x,use k y]) | k <- if r then lanes else [0]]
      code inside = concatMap emit (filter (\(_,_,_,_,_,c) -> c == inside) ops)
      start = concat [[calc (index k) move (OVar row) (OInt k),SSet (partial k) (RAtom (OInt unit))] | k <- tail lanes]
      update = [SSet (partial k) (RPrim op [OVar (partial k),use k value]) | k <- lanes]
      finish = [SSet acc (RPrim op [OVar acc,OVar (partial k)]) | k <- tail lanes] ++ [SReturn (OVar acc)]
      step = code True ++ update ++ [SSet j (RPrim advance [OVar j,OInt 1]),SContinue]
      body = take (length (mfParams fn)) (mfBody fn) ++ start ++ code False ++
             [SLoop [test "stop" (if strEq advance "+" then ">=" else "<=") (OVar j) end,SIf (OVar (flag "stop")) finish step]]
  in MFun name (mfParams fn) MInt (mfInRegion fn) body

-- The signed candidate must advance in the correct direction and fit.
-- A wrapped value fails the direction test, preserving the scalar tail.
tileRectangle :: (MFun -> Bool) -> StrMap MFun -> MFun -> Maybe (MFun,MFun)
tileRectangle fits table outer =
  let tile i acc end move fn args start inner shape@(RectLoop captured _ _ bound dir _ _) row ops op unit value =
        let cost = length [() | (_,_,_,_,r,c) <- ops,r && c]
            up = strEq move "+"
            build n = rectWorker (strConcat [mfName outer,"_tile",showInt n]) n move inner shape row ops op unit value
            preferWide = cost <= 3 && length ops <= 6 && fits (build 4)
            width = if preferWide then 4 else 2
            worker = build width
            name = mfName worker
            step call next = [SSet acc (RCall call args),SSet i next,SContinue]
            body = [calc "after" move (OVar i) (OInt width),
                    test "fits" (if up then "<=" else ">=") (val "after") end,
                    choose "extent" "fits" (val "after") (OVar i),
                    test "full" (if up then ">" else "<") (val "extent") (OVar i),
                    SIf (OVar (flag "full")) (step name (RAtom (val "after"))) (step fn (RPrim move [OVar i,OInt 1]))]
            loop work = SLoop [test "stop" (if up then ">=" else "<=") (OVar i) end,
                               SIf (OVar (flag "stop")) [SReturn (OVar acc)] work]
            stop = case bound of
              OVar v -> case lookupStr (mvName v) (zip (map mvName captured) args) of
                Just b -> b
                _ -> die "missing inner loop bound"
              _ -> bound
            (lo,hi) = if strEq dir "+" then (start,stop) else (stop,start)
            -- With only two lanes the full-tile guard and independent
            -- accumulators can dominate short inner loops. Masking the low
            -- bits tests the unsigned span even across signed zero.
            run = if width == 4 then [loop body] else
                    [calc "span" "-" hi lo,calc "groups" "fast.andI" (val "span") (OInt (-8)),
                     test "short" "==" (val "groups") (OInt 0),
                     SIf (OVar (flag "short")) [loop (step fn (RPrim move [OVar i,OInt 1]))] [loop body]]
            enter = [test "empty" ">=" lo hi,SIf (OVar (flag "empty")) [SReturn (OVar acc)] run]
            ps = mfParams outer
            changed = MFun (mfName outer) ps MInt (mfInRegion outer) (take (length ps) (mfBody outer) ++ enter)
        in if smMember name table || not (fits changed && fits worker) then Nothing else Just (changed,worker)
  in case if mtyEq (mfRet outer) MInt then rectLoop outer else Nothing of
       Just (RectLoop caps i acc end move [SSet v (RCall fn args)] result) | sameOperand result (OVar v) ->
         case (smLookup fn table,reverse args) of
           (Just inner,OVar seed:start:rev) | mvarEq seed acc && rectOperand caps start && all (rectOperand (i:caps)) rev ->
             case if mtyEq (mfRet inner) MInt then rectLoop inner else Nothing of
               Just shape@(RectLoop captured _ _ _ _ _ _) | length captured == length rev ->
                 case [p | (p,a) <- zip captured (reverse rev),sameOperand a (OVar i)] of
                   [row] -> case rectCell row shape of
                     Just (ops,op,unit,value) -> tile i acc end move fn args start inner shape row ops op unit value
                     _ -> Nothing
                   _ -> Nothing
               _ -> Nothing
           _ -> Nothing
       _ -> Nothing

-- An axis is a fresh coordinate and its invariant, exclusive bound.
-- Decode the address as a mixed-radix bijection, fastest axis first.
-- Each digit must occur once and its multiplier must be its own bound.
type MemoryAxis = (Str,Operand)
type MemoryDefs = [(Str,(Str,Operand,Operand))]

memoryOrder :: [MemoryAxis] -> MemoryDefs -> Operand -> Maybe [MemoryAxis]
memoryOrder axes defs addr =
  let def (OVar v) = lookupStr (mvName v) defs
      def _ = Nothing
      decode [(x,n)] a | sameOperand a (val x) = Just [(x,n)]
      decode remaining a = case def a of
        Just ("+",u,v) ->
          let digit i prod = case [p | p <- remaining,sameOperand i (val (fst p))] of
                [p@(x,n)] -> case def prod of
                  Just ("*",a,b) | sameOperand a n || sameOperand b n ->
                    let rest = filter (\(y,_) -> not (strEq x y)) remaining
                    in case decode rest (if sameOperand a n then b else a) of
                      Just ps -> Just (p:ps)
                      _ -> Nothing
                  _ -> Nothing
                _ -> Nothing
          in if length remaining <= 1 then Nothing else case digit u v of
               Just order -> Just order
               _ -> digit v u
        _ -> Nothing
  in decode axes addr

-- Map only the explicit captures, axes and earlier scalar definitions.
-- In particular, no dropped induction update or unexamined list can
-- be referenced by the rewritten cell.
memoryArg :: [(Str,Operand)] -> Operand -> Maybe Operand
memoryArg _ a@(OInt _) = Just a
memoryArg env (OVar (MVar x MInt _)) = lookupStr x env
memoryArg _ _ = Nothing

-- Admit an in-place read/modify/write, or a read of the first plane
-- and a transposed store into the second. A neighbouring or differently
-- permuted read in the same plane could carry a dependence.
memoryCell :: [MemoryAxis] -> MVar -> [(Str,Operand)] -> RectLoop -> Maybe ([MemoryAxis],Bool,[MStmt])
memoryCell axes buf env (RectLoop _ _ acc _ _ ops result) =
  let def defs (OVar v) = lookupStr (mvName v) defs
      def _ _ = Nothing
      plane defs a = case (axes,def defs a) of
        ([(_,m),(_,n)],Just ("*",x,y)) ->
          (sameOperand x m && sameOperand y n) || (sameOperand x n && sameOperand y m)
        _ -> False
      split defs p = case def defs p of
        Just ("+",x,y) | plane defs x -> (True,y)
        Just ("+",x,y) | plane defs y -> (True,x)
        _ -> (False,p)
      build names defs rev reads [SSet dst (RPrim "fast.listPoke" [OVar base,index,value])]
        | mvarEq base acc && sameOperand result (OVar dst) =
          case (memoryArg names index,memoryArg names value,reads) of
            (Just p,Just z,[src]) ->
              let (two,offset) = split defs p
              in case (memoryOrder axes defs src,memoryOrder axes defs offset) of
                (Just from,Just to) | all (\(a,b) -> strEq (fst a) (fst b)) (zip from (if two then reverse to else to)) ->
                  let store = SSet buf (RPrim "fast.listPoke" [OVar buf,p,z])
                  in Just (to,two,reverse (store:rev))
                _ -> Nothing
            _ -> Nothing
      build names defs rev reads (SSet dst (RPrim op [x,y]):rest) | mtyEq (mvTy dst) MInt =
        let v = local (strAppend "cell_" (showInt (length rev)))
            next = (mvName dst,OVar v):names
        in case (memoryArg names x,memoryArg names y) of
          (Just a,Just b) | elemStr op ["+","-","*","fast.andI","fast.orI","fast.xorI"] ->
            build next ((mvName v,(op,a,b)):defs) (SSet v (RPrim op [a,b]):rev) reads rest
          (_,Just index) | strEq op "fast.packedAt" && sameOperand x (OVar acc) && null reads ->
            build next defs (SSet v (RPrim "fast.packedAtKnown" [OVar buf,index]):rev) [index] rest
          _ -> Nothing
      build _ _ _ _ _ = Nothing
  in if length ops > 32 then Nothing else build env [] [] [] ops

-- Hoist the coefficients of s*i+b in wrapping i64 arithmetic. An
-- inner loop may capture arbitrary expressions of the outer coordinates.
-- The two loads and the final store remain ordered in the residual body.
zipLoop :: [Layout] -> MFun -> Maybe MFun
zipLoop layouts fn =
  let ps = mfParams fn
      old = mfBody fn
      modes = [("+",1),("-",2),("fast.xorI",3),("fast.andI",4),("fast.orI",5),("*",6)]
      match caps i dst end ops result =
        let view v = mtyEq (mvTy v) (mvTy dst) && any (mvarEq v) (dst:caps)
            zero = OInt 0
            one = OInt 1
            form env (OVar v) | mvarEq v i = Just (one,zero)
            form env a | rectOperand caps a = Just (zero,a)
            form env (OVar v) = lookupStr (mvName v) env
            form _ _ = Nothing
            arithmetic key op a b =
              if (strEq op "+" || strEq op "-") && sameOperand b zero then (a,[])
              else if strEq op "+" && sameOperand a zero then (b,[])
              else if strEq op "*" && (sameOperand a zero || sameOperand b zero) then (zero,[])
              else if strEq op "*" && sameOperand a one then (b,[])
              else if strEq op "*" && sameOperand b one then (a,[])
              else (val key,[calc key op a b])
            combine v op (s,a) (t,b) =
              let mul = strEq op "*"
                  slope = strAppend "slope_" (mvName v)
                  (u,left) = if not mul then arithmetic slope op s t
                             else if sameOperand s zero then arithmetic slope op a t
                             else arithmetic slope op s b
                  (c,right) = arithmetic (strAppend "bias_" (mvName v)) op a b
              in if mul && not (sameOperand s zero || sameOperand t zero) then Nothing
                 else Just ((u,c),left ++ right)
            version env setup x p y q r mode = case (form env p,form env q,form env r) of
              (Just (sx,ox),Just (sy,oy),Just (sz,oz)) ->
                let common = all (sameOperand one) [sx,sy,sz] && all (sameOperand ox) [oy,oz]
                    args = [OVar x,OVar y,OVar dst,OVar i,end]
                    call = if common then RPrim "fast.tryZipInt" (args ++ [ox,OInt mode])
                           else RPrim "fast.tryAffineInt" (args ++ [sx,ox,sy,oy,sz,oz,OInt mode])
                    guard = [SSet (local "zip") call,test "zipped" "==" (val "zip") one]
                    body = take (length ps) old ++ setup ++ guard ++
                           [SIf (OVar (flag "zipped")) [SReturn (OVar dst)] (drop (length ps) old)]
                in Just (MFun (mfName fn) ps (mfRet fn) (mfInRegion fn) body)
              _ -> Nothing
            kernel env setup [SSet a (RPrim "fast.packedAt" [OVar x,p]),
                              SSet out (RPrim "fast.listPoke" [OVar buf,q,OVar v])]
              | view x && mvarEq buf dst && mvarEq a v &&
                sameOperand result (OVar out) = version env setup x p x p q 0
            kernel env setup [SSet a (RPrim "fast.packedAt" [OVar x,p]),
                              SSet b (RPrim "fast.packedAt" [OVar y,q]),
                              SSet v (RPrim op [OVar u,OVar w]),
                              SSet out (RPrim "fast.listPoke" [OVar buf,r,OVar value])]
              | view x && view y && mvarEq buf dst && mvarEq v value && sameOperand result (OVar out) =
                  case lookupStr op modes of
                    Just mode | mvarEq a u && mvarEq b w -> version env setup x p y q r mode
                    Just mode | mvarEq a w && mvarEq b u -> version env setup y q x p r mode
                    _ -> Nothing
            kernel _ _ _ = Nothing
            scan env setup rev [] = kernel env setup (reverse rev)
            scan env setup rev (stmt:rest) =
              let keep _ = scan env setup (stmt:rev) rest
              in case stmt of
                SSet v (RPrim op [a,b]) | elemStr op ["+","-","*"] ->
                  case (form env a,form env b) of
                    (Just x,Just y) -> case combine v op x y of
                      Just (pair,more) -> scan ((mvName v,pair):env) (setup ++ more) rev rest
                      _ -> Nothing
                    _ -> keep ()
                _ -> keep ()
        in if length ops > 32 then Nothing else scan [] [] [] ops
  in case mfRet fn of
       MList k -> case listElement (nth layouts k) of
         Just MInt -> case rectLoopWith True fn of
           Just (RectLoop caps i dst end "+" ops result) -> match caps i dst end ops result
           _ -> Nothing
         _ -> Nothing
       _ -> Nothing

-- Cache geometry affects only the suggested strip width. Clamp the
-- hint in MIR so every hardware configuration makes bounded progress.
memoryStrip :: Str -> Operand -> Operand -> ([MStmt],[MStmt])
memoryStrip x m stride =
  let end = [calc "limit" "+" (val "base") (val "width"),test "tail" ">" (val "limit") m,
             choose "stop" "tail" m (val "limit")]
      setup = [SSet (local "hint") (RPrim "fast.blockRows" [stride]),
               test "small" "<" (val "hint") (OInt 1),choose "atleast" "small" (OInt 1) (val "hint"),
               test "large" ">" (val "atleast") (OInt 32),choose "width" "large" (OInt 32) (val "atleast"),
               assign "base" (OInt 0)] ++ end
      advance = [assign "base" (val "stop"),assign x (val "base")] ++ end ++ [SContinue]
  in (setup,advance)

-- The product is computed with wrapping instructions, but used only
-- after proving the extents positive and small enough for two planes
-- of 8-byte cells. The original loop handles every failed guard.
memorySchedule :: MFun -> MVar -> MVar -> [MemoryAxis] -> Bool -> [MStmt] -> MFun
memorySchedule fn start buf order two cell =
  let ps = mfParams fn
      old = mfBody fn
      bound = case length order of { 2 -> 536870912; 3 -> 524288; _ -> 16384 }
      check n = [test "positive" ">" n (OInt 0),choose "ok" "positive" (val "ok") (OInt 0),
                 test "safe" "<=" n (OInt bound),choose "ok" "safe" (val "ok") (OInt 0),
                 calc "count" "*" (val "count") n]
      -- A short column loop can keep its destination lines live. For
      -- tall matrices, retain that loop if the line count fits 32 KiB
      -- and the destination stride does not pin it to at most eight
      -- sets. Small heights already fit the largest source strip.
      locality = case order of
        [(_,m),(_,n)] | two ->
          [calc "pitch" "fast.andI" m (OInt 63),test "aligned" "==" (val "pitch") (OInt 0),
           choose "prefer" "aligned" (val "ok") (OInt 0),test "many" ">" n (OInt 512),
           choose "prefer" "many" (val "ok") (val "prefer"),test "few" "<=" m (OInt 32),
           choose "ok" "few" (val "ok") (val "prefer")]
        _ -> []
      guards = [test "zero" "==" (OVar start) (OInt 0),choose "ok" "zero" (OInt 1) (OInt 0),
                assign "count" (OInt 1)] ++ concatMap (check . snd) order ++ locality ++
               [SSet (local "capacity") (RPrim "fast.listSpan" [OVar buf]),
                calc "need" "*" (val "count") (OInt (if two then 2 else 1)),
                test "room" ">=" (val "capacity") (val "need"),choose "ok" "room" (val "ok") (OInt 0),
                test "permuted" "==" (val "ok") (OInt 1)]
      (setup,next) = case order of
        [(x,m),(_,n)] | two -> memoryStrip x m n
        _ -> ([],[SContinue])
      carry [] = next
      carry ((x,n):rest) =
        let strip = two && not (null rest)
            after = if strip then val "stop" else n
            reset = if strip then val "base" else OInt 0
        in [calc x "+" (val x) (OInt 1),test "carry" ">=" (val x) after,
            SIf (OVar (flag "carry")) (assign x reset : carry rest) [SContinue]]
      step = cell ++ [calc "left" "-" (val "left") (OInt 1)] ++ carry order
      loop = SLoop [test "done" "==" (val "left") (OInt 0),SIf (OVar (flag "done")) [SReturn (OVar buf)] step]
      fast = map (\(x,_) -> assign x (OInt 0)) order ++ setup ++ [assign "left" (val "count"),loop]
      body = take (length ps) old ++ guards ++ [SIf (OVar (flag "permuted")) fast (drop (length ps) old)]
  in MFun (mfName fn) ps (mfRet fn) (mfInRegion fn) body

-- Recover a perfect nest through direct TCO workers. Bounds may depend
-- only on root captures. Inner starts, back edges and the accumulator
-- chain are all checked before changing the memory order.
memoryNest :: [Layout] -> StrMap MFun -> MFun -> Maybe MFun
memoryNest layouts table outer =
  let descend root start buf axes env shape@(RectLoop _ i acc end "+" ops result) =
        let x = strAppend "axis_" (showInt (length axes))
            names = (mvName i,val x):env
            arg = memoryArg names
        in case memoryArg env end of
          Just bound | rectOperand root bound ->
            let dims = axes ++ [(x,bound)]
            in case ops of
              [SSet v (RCall callee args)] | length dims < 4 && sameOperand result (OVar v) ->
                case (smLookup callee table,reverse args) of
                  (Just fn,OVar seed:OInt 0:rev) | mvarEq seed acc && mtyEq (mfRet fn) (mvTy acc) ->
                    case rectLoop fn of
                      Just inner@(RectLoop captures _ _ _ _ _ _) ->
                        let mapped = [a | r <- reverse rev,Just a <- [arg r]]
                        in if length mapped /= length rev || length mapped /= length captures then Nothing
                           else descend root start buf dims (zip (map mvName captures) mapped) inner
                      _ -> Nothing
                  _ -> Nothing
              _ | length dims >= 2 -> case memoryCell dims buf names shape of
                    Just (order,two,cell) -> Just (memorySchedule outer start buf order two cell)
                    _ -> Nothing
              _ -> Nothing
          _ -> Nothing
      descend _ _ _ _ _ _ = Nothing
  in case mfRet outer of
       MList k -> case listElement (nth layouts k) of
         Just MInt -> case rectLoop outer of
           Just loop@(RectLoop caps i acc _ _ _ _) ->
             descend caps i acc [] [(mvName v,OVar v) | v <- caps] loop
           _ -> Nothing
         _ -> Nothing
       _ -> Nothing

algebraNames :: [Str]
algebraNames = ["recurrence","periodic","affine","doubling"]

algebraPass :: Int -> [Str] -> MProg -> Maybe MProg
algebraPass limit passes (MProg layouts functions mainFn exports) =
  let enabled name = elemStr name passes
      table = if enabled "affine" || enabled "periodic" then smFromList [(mfName f,f) | f <- functions] else smEmpty
      match name [n] body | enabled "recurrence" || enabled "doubling" =
        recurrence (enabled "recurrence") (enabled "doubling") name n body
      match _ [n,seed] body | enabled "periodic" = countdown n seed body
      match _ [_,_,_] body =
        case if enabled "periodic" then periodicRange table body else Nothing of
          Nothing | enabled "affine" -> rangeLoop table body
          rule -> rule
      match _ _ _ = Nothing
      attempt (MFun name params MInt region body)
        | all (\v -> mtyEq (mvTy v) MInt) params =
          case match name params body of
            Just bs ->
              let f = MFun name params MInt region bs
                  conflict v = strStartsWith "alg_" (mvName v)
              in if funFrameBytes layouts f <= limit && not (any conflict (params ++ collectLocals body))
                 then Just f else Nothing
            Nothing -> Nothing
      attempt _ = Nothing
      fits f = funFrameBytes layouts f <= limit
      step (fs,changed) fn = case attempt fn of
        Just optimized -> (optimized:fs,True)
        Nothing | enabled "affine" -> case tileRectangle fits table fn of
          Just (outer,worker) -> (worker:outer:fs,True)
          _ -> case memoryNest layouts table fn of
            Just f | fits f -> (f:fs,True)
            _ -> case zipLoop layouts fn of
              Just f | fits f -> (f:fs,True)
              _ -> (fn:fs,changed)
        Nothing -> (fn:fs,changed)
      (rev,changed) = foldl step ([],False) functions
  in if changed then Just (MProg layouts (reverse rev) mainFn exports) else Nothing
