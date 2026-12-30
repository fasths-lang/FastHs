module Fhs.MirOpt where
import Fhs.Util
import Fhs.StrMap
import Fhs.Types
import Fhs.Spec (FExport(..))
import Fhs.Mir
import Fhs.MirFunctions
import Fhs.MirDemand
import Fhs.MirAlgebra (algebraNames, algebraPass)
import Fhs.MirBounds
import Fhs.MirCheck (checkMirProgram, checkSafeProgram)

mirPassNames :: [Str]
mirPassNames = algebraNames ++ ["const", "sccp", "sroa", "cse", "gvn", "inline", "sink", "dce", "ssa", "licm", "mask", "loops", "merge", "mutual", "range", "bounds", "regions", "escape", "stack", "reuse", "update", "tags", "demand"]

-- Keep diagnostics on the program as written. An unreachable illegal
-- primitive must not disappear before safe-mode or worker validation.
foreign import ccall "fhs_verifier_space" verifierSpace :: IO Int

verifyMir :: Int -> Bool -> MProg -> IO ()
verifyMir limit safe prog = do
  space <- verifierSpace
  withRegion space (verifyInRegion limit safe prog)

-- No allocation may intervene between reading the available capacity
-- and entering the child region. Only () can escape a successful check.
verifyInRegion :: Int -> Bool -> MProg -> IO ()
verifyInRegion limit safe prog = do
  case checkMirProgram limit prog of
    Left err -> die err
    Right () -> return ()
  when safe $
    case checkSafeProgram prog of
      Left err -> die err
      Right () -> return ()

runMirPipeline :: Bool -> [Str] -> Int -> Bool -> [Str] -> Bool -> Bool -> (MProg -> MProg) -> MProg -> IO MProg
runMirPipeline fusion hot limit safe passes reassoc byIndex indexed input = do
  verifyMir limit safe input
  let prog = if byIndex then indexed input else input
      algebra = any (\p -> elemStr p algebraNames) passes
      other = any (\p -> not (elemStr p algebraNames)) passes
      changed = if algebra then algebraPass limit passes prog else Nothing
      finish output = do
        verifyMir limit safe output
        return output
  if other then finish (optimizeMir fusion hot limit passes reassoc (case changed of { Just p -> p; Nothing -> prog }))
  else do
    case changed of
      Nothing -> if byIndex then finish prog else return prog
      Just p -> finish p

optimizeMir :: Bool -> [Str] -> Int -> [Str] -> Bool -> MProg -> MProg
optimizeMir fusion hot limit passes reassoc (MProg layouts funs mainFn exports) =
  let enabled p = elemStr p passes
      ip = enabled "const"
      fold = enabled "sccp"
      scalar = enabled "sroa"
      external = mainFn : map (\(FExport _ fn _ _ _) -> fn) exports ++ map snd (parallelSites funs)
      streamed = if enabled "bounds" then inlineGeneratedFolds limit layouts funs else funs
      specialize f = splitReduction reassoc limit layouts f
      narrowed = if enabled "bounds" then map specialize streamed else streamed
      called = if enabled "inline" then inlineSmall narrowed else narrowed
      bounded = if enabled "range" || enabled "bounds"
                then boundsPass (enabled "range") (enabled "bounds") external called else called
      summaries = if ip then collectCalls external bounded else (smEmpty, smEmpty)
      fs1 = if ip || fold || scalar then map (propagate summaries fold scalar) bounded else bounded
      global = enabled "gvn"
      moved = if enabled "licm" then map hoistInvariants fs1 else fs1
      sunk = if enabled "sink" then sinkBranches False moved else moved
      selected = if enabled "mask" then map (rewriteBody selectInt) sunk else sunk
      fs2 = if global || enabled "cse" then map (rewriteBody (common global [] [])) selected else selected
      fs3 = if enabled "dce" then eliminateDead fs2 else fs2
      merged = if enabled "merge" then mergeFunctions external fs3 else fs3
      final = if enabled "mutual" then mutualLoops limit layouts merged else merged
      placed = if enabled "escape" && enabled "stack" then exposeCells limit layouts final else final
      result = if enabled "demand" then demandPass fusion hot limit layouts external placed else placed
  in if enabled "demand" then compactProducts (MProg layouts result mainFn exports)
     else MProg layouts result mainFn exports

demandPass :: Bool -> [Str] -> Int -> [Layout] -> [Str] -> [MFun] -> [MFun]
demandPass fusion hot limit ls roots fs =
  let info f = (f,foldl writes (foldl addVar smEmpty (mfParams f)) (mfBody f),
                  foldl reads smEmpty (mfBody f))
      forward (f,d,_) = rewriteBody (forwardProducts d) f
      simplify xs = eliminateDead (map (forward . info) xs)
      table = foldl (\m f -> smInsert (mfName f) f m) smEmpty fs
      prepare f = packedPrefixes table (info (fuseReductions fusion table f))
      clean = eliminateDead (map (rewriteBody (normalizeProducts ls) . prepare) fs)
      -- Removing one tuple can expose another at a tail call. Limit the
      -- number of sweeps independently of the input call graph.
      narrow xs =
        let plans = resultPlans ls roots (map info xs)
        in simplify (map (narrowResults plans) xs)
      smaller = narrow (narrow clean)
      args = simplify (narrowInputs ls roots (map info smaller))
      result = sinkBranches True (costInline hot args)
      fresh f = not (any (strStartsWith "dem_" . mvName) (mfParams f ++ collectLocals (mfBody f)))
  in if all fresh fs && all (\f -> funFrameBytes ls f <= limit) result then result else fs

rewriteBody :: ([MStmt] -> [MStmt]) -> MFun -> MFun
rewriteBody f (MFun name ps ty region body) = MFun name ps ty region (f body)

-- Expose a signed 32-bit conversion to the vectorizer when every index
-- fits. Keep the induction, all floating operations and their order intact.
-- Only version a flat unit-stride loop with a single, checked back edge.
narrowFloatIndex :: Int -> [Layout] -> MFun -> MFun
narrowFloatIndex limit layouts fn@(MFun name ps ty region body) =
  let arity = length ps
      init = take arity body
      vs = [v | SSet v (RAtom (OVar _)) <- init]
      assigned (SSet _ _) = True
      assigned _ = False
      arithmetic (SSet _ (RPrim op _)) =
        elemStr op ["+","-","*"] || strStartsWith "fast.f64." op || strStartsWith "fast.f32." op
      arithmetic _ = False
      convert i (SSet _ (RPrim op [OVar v])) =
        mvarEq v i && elemStr op ["fast.f64.fromInt","fast.f32.fromInt"]
      convert _ _ = False
      build check cond i n exit work =
        let count = length work - 2*arity - 1
            ops = take count work
            moves = drop count work
            saves = [(v,a) | SSet v (RAtom a) <- take arity moves]
            args = map snd saves
            updates = zipWith (\v pair -> SSet v (RAtom (OVar (fst pair)))) vs saves
            pair v x = any (\(u,a) -> mvarEq v u && sameOperand a (OVar x)) (zip vs args)
            inc (SSet v (RPrim "+" [OVar old,OInt 1])) = mvarEq old i && pair i v
            inc _ = False
            int tag = MVar (strAppend "narrow_" tag) MInt SReg
            ordered = MVar "narrow_ordered" MBool SReg
            fits = MVar "narrow_fits" MBool SReg
            change s@(SSet dst (RPrim op _)) | convert i s =
              [SSet (int "high") (RPrim "fast.shlI" [OVar i,OInt 32]),
               SSet (int "index") (RPrim "fast.ashrI" [OVar (int "high"),OInt 32]),
               SSet dst (RPrim op [OVar (int "index")])]
            change s = [s]
            short = SLoop [check,SIf (OVar cond) exit (concatMap change ops ++ moves)]
            guards = [SSet ordered (RPrim "<=" [OVar i,OVar n]),
                      SSet (int "ends") (RPrim "fast.orI" [OVar i,OVar n]),
                      SSet (int "range") (RPrim "fast.selectInt" [OVar ordered,OVar (int "ends"),OInt (-1)]),
                      SSet fits (RPrim "fast.ule" [OVar (int "range"),OInt 2147483647])]
            candidate = MFun name ps ty region (init ++ guards ++ [SIf (OVar fits) [short] (drop arity body)])
            names = map mvName (cond:vs ++ [v | SSet v _ <- ops ++ take arity moves])
            returns = case reverse exit of { SReturn _:rest -> all assigned rest; _ -> False }
        in if count > 0 && count <= 32 && length (filter (convert i) ops) == 1 &&
              returns && all arithmetic ops && any inc ops && pair n n && not (mvarEq i n) &&
              length args == arity && length names == length (nubStr names) &&
              equivalent (drop arity moves) (updates ++ [SContinue]) &&
              not (any (\v -> strStartsWith "narrow_" (mvName v)) (ps ++ collectLocals body)) &&
              funFrameBytes layouts candidate <= limit
           then candidate else fn
  in case drop arity body of
       [SLoop [check@(SSet t (RPrim "==" [OVar i,OVar n])), SIf (OVar cond) exit work]]
         | mvarEq t cond && mtyEq (mvTy i) MInt && mtyEq (mvTy n) MInt &&
           length vs == arity -> build check cond i n exit work
       _ -> fn

-- Only the induction variable and the sum may change. A call, store,
-- branch, dependent load or second use of the sum keeps the scalar loop.
-- Checked integer reads must have the exact induction index. Their full
-- spans are checked before the first load. Read-only aliases can overlap.
-- Floating addition still requires explicit permission to change the tree.
splitReduction :: Bool -> Int -> [Layout] -> MFun -> MFun
splitReduction reassoc limit layouts fn@(MFun name ps ty region body) =
  let arity = length ps
      init = take arity body
      vs = [v | SSet v (RAtom (OVar _)) <- init]
      fallback = narrowFloatIndex limit layouts fn
      integer = mtyEq ty MInt
      prefix = if integer then "lanes_" else "splitfp_"
      build add zero cond i n acc work =
        let count = length work - 2*arity - 1
            ops = take count work
            moves = drop count work
            saves = [(v,a) | SSet v (RAtom a) <- take arity moves]
            updates = zipWith (\v pair -> SSet v (RAtom (OVar (fst pair)))) vs saves
            carried = zip vs (map snd saves)
            feeds v x = any (\(u,a) -> mvarEq v u && sameOperand a (OVar x)) carried
            stable (u,a) = mvarEq u i || mvarEq u acc || sameOperand a (OVar u)
            inc (SSet dst (RPrim "+" [OVar old,OInt 1])) = mvarEq old i && feeds i dst
            inc _ = False
            load p = elemStr p ["fast.packedAt","fast.packedAtKnown"]
            streams = [a | SSet _ (RPrim p [OVar a,_]) <- ops, load p]
            reduction dst p xs = (strEq p add ||
              (integer && strEq p "-" && sameOperand (OVar acc) (head xs))) && feeds acc dst &&
              length (filter (sameOperand (OVar acc)) xs) == 1
            total p = case floatPrim p of
              Just (_,FPBinary _) -> True
              Just (_,FPFromInt) -> True
              Just (_,FPNeg) -> True
              _ -> elemStr p ["+","-","*","fast.andI","fast.orI","fast.xorI"]
            scalar (SSet dst (RPrim p [OVar a,OVar j])) | load p =
              integer && member a vs && mvarEq j i && mtyEq (mvTy dst) MInt && not (feeds acc dst)
            scalar (SSet dst (RPrim p xs)) =
              total p && (if feeds acc dst then reduction dst p xs else not (any (sameOperand (OVar acc)) xs))
            scalar _ = False
            temps = [v | SSet v _ <- ops]
            member v vars = any (mvarEq v) vars
            names = map mvName (cond:vs ++ temps ++ map fst saves)
            local tag t = MVar (strAppend prefix tag) t SReg
            unchecked (SSet v (RPrim p args)) | load p = SSet v (RPrim "fast.packedAtForward" args)
            unchecked s = s
            lane j = local (strAppend "sum" (showInt j)) ty
            index j = local (strAppend "idx" (showInt j)) MInt
            chunk j =
              let rename x = if mvarEq x i then index j
                             else if mvarEq x acc then lane j
                             else if member x temps then local (strConcat ["t",showInt j,"_",mvName x]) (mvTy x)
                             else x
                  update = [SSet (lane j) (RAtom (OVar (rename x))) | (v,OVar x) <- carried, mvarEq acc v]
              in [SSet (index j) (RPrim "+" [OVar i,OInt j])] ++ renameBlock rename id (map unchecked ops) ++ update
            distance = local "distance" MInt
            ordered = local "ordered" MBool
            available = local "available" MInt
            long = local "long" MBool
            full = local "full" MBool
            measure = SSet distance (RPrim "-" [OVar n,OVar i])
            nonnegative = local "nonnegative" MBool
            valid = local "valid" MBool
            extent = local "extent" MInt
            bound a = [SSet extent (RPrim "fast.listSpan" [OVar a]),
                       SSet valid (RPrim "<=" [OVar n,OVar extent]),
                       SSet available (RPrim "fast.selectInt" [OVar valid,OVar available,OInt 0])]
            checks = if integer then
                       [SSet nonnegative (RPrim "<=" [OInt 0,OVar i]),
                        SSet available (RPrim "fast.selectInt" [OVar nonnegative,OVar available,OInt 0])] ++
                       concatMap bound streams else []
            -- Amortize each span check. Spend the extra unroll budget only
            -- on low-pressure streams beyond a nominal 32 KiB working set.
            minimumCount = if integer then 8 * length streams else 8
            tests = [measure, SSet ordered (RPrim "<=" [OVar i,OVar n]),
                     SSet available (RPrim "fast.selectInt" [OVar ordered,OVar distance,OInt 0])] ++
                     checks ++ [SSet long (RPrim "fast.ule" [OInt minimumCount,OVar available])]
            seeds = SSet (lane 0) (RAtom (OVar acc)) : map (\j -> SSet (lane j) (RAtom zero)) [1,2,3]
            group = concatMap chunk [0,1,2,3] ++ [SSet i (RPrim "+" [OVar i,OInt 4])]
            join dst x y = SSet dst (RPrim add [OVar x,OVar y])
            left = local "left" ty
            right = local "right" ty
            tailLoop = drop arity body
            done = [join left (lane 0) (lane 1),join right (lane 2) (lane 3),join acc left right] ++ tailLoop
            loop width actions = [SLoop [measure,SSet full (RPrim "fast.ule" [OInt width,OVar distance]),
                                         SIf (OVar full) (actions ++ [SContinue]) done]]
            small = loop 4 group
            beyond = local "streaming" MBool
            cache = quot 4096 (max 1 (length streams))
            selected = if integer && count <= 8 then
                         [SSet beyond (RPrim "fast.ult" [OInt cache,OVar available]),
                          SIf (OVar beyond) (loop 8 (group ++ group)) small]
                       else small
            candidate = MFun name ps ty region (init ++ tests ++ [SIf (OVar long) (seeds ++ selected) tailLoop])
            shape = if integer then not (null streams) && length streams <= 3 && count <= 12
                    else null streams && count <= 24
        in if count >= 2 && shape && length vs == arity && length saves == arity &&
              member i vs && member n vs && not (mvarEq i n) && mtyEq (mvTy i) MInt &&
              all stable carried && any inc ops && any (feeds acc) temps && all scalar ops &&
              equivalent (drop arity moves) (updates ++ [SContinue]) &&
              length names == length (nubStr names) &&
              not (any (\v -> strStartsWith prefix (mvName v)) (ps ++ collectLocals body)) &&
              funFrameBytes layouts candidate <= limit
           then candidate else fallback
  in case drop arity body of
       [SLoop [SSet t (RPrim "==" [OVar i,OVar n]),SIf (OVar c) [SReturn (OVar acc)] work]]
         | mvarEq t c -> case ty of
           MInt -> build "+" (OInt 0) c i n acc work
           MFloat w | reassoc ->
             let add = if fpBits w == 32 then "fast.f32.add" else "fast.f64.add"
                 zero = OFloat w (if fpBits w == 32 then 2147483648 else minBound)
             in build add zero c i n acc work
           _ -> fallback
       _ -> fallback

-- Only fold wrapping integer operations with exactly the LLVM semantics.
-- In particular division, allocation and bounds checks are never speculated.
foldInteger :: Str -> [Operand] -> MRhs
foldInteger p xs =
  let original = RPrim p xs
      int n = RAtom (OInt n)
      bool b = RAtom (OBool b)
  in case xs of
    [OInt a, OInt b] ->
      if strEq p "+" then int (a + b)
      else if strEq p "-" then int (a - b)
      else if strEq p "*" then int (a * b)
      else if strEq p "==" then bool (a == b)
      else if strEq p "/=" then bool (a /= b)
      else if strEq p "<" then bool (a < b)
      else if strEq p ">" then bool (a > b)
      else if strEq p "<=" then bool (a <= b)
      else if strEq p ">=" then bool (a >= b)
      else if strEq p "fast.andI" then int (andI a b)
      else if strEq p "fast.orI" then int (orI a b)
      else if strEq p "fast.xorI" then int (xorI a b)
      else if strEq p "fast.shlI" then int (shlI a (andI b 63))
      else if strEq p "fast.shrI" then int (shrI a (andI b 63))
      else if strEq p "fast.ashrI" then int (ashrI a (andI b 63))
      else original
    [OInt a] -> if strEq p "neg" then int (0 - a) else original
    _ -> original

-- Absence of a flow environment means the edge is unreachable. Within
-- a reachable block keep only constants and known value constructors.
data Knowledge = Varying | Exact Operand | Constructed Int [Maybe Operand]
type Facts = StrMap Knowledge
type Calls = (StrMap [Knowledge], StrMap Knowledge)

fact :: Facts -> Operand -> Knowledge
fact env x =
  case x of
    OVar v -> case smLookup (mvName v) env of { Just k -> k; Nothing -> Varying }
    OInt _ -> Exact x
    OBool _ -> Exact x
    OFloat _ _ -> Exact x
    _ -> Varying

constant :: Facts -> Operand -> Operand
constant env x = case fact env x of { Exact y -> y; _ -> x }

putFact :: Str -> Knowledge -> Facts -> Facts
putFact k Varying env = if smMember k env then smInsert k Varying env else env
putFact k x env = smInsert k x env

meetField :: Maybe Operand -> Maybe Operand -> Maybe Operand
meetField (Just x) (Just y) = if sameOperand x y then Just x else Nothing
meetField _ _ = Nothing

meetFact :: Knowledge -> Knowledge -> Knowledge
meetFact (Exact x) (Exact y) = if sameOperand x y then Exact x else Varying
meetFact (Constructed t xs) (Constructed u ys) =
  if t == u then Constructed t (zipWith meetField xs ys) else Varying
meetFact _ _ = Varying

joinFlow :: Maybe Facts -> Maybe Facts -> Maybe Facts
joinFlow Nothing y = y
joinFlow x Nothing = x
joinFlow (Just xs) (Just ys) =
  let add env (k, x) = case smLookup k ys of
                          Just y -> putFact k (meetFact x y) env
                          Nothing -> env
  in Just (foldl add smEmpty (smToList xs))

-- Constructors are copied by value. Never substitute a live mutable loop
-- variable for an earlier snapshot of its contents. Function parameters are
-- immutable. Cross-function facts may contain literals only.
rhsFact :: Bool -> StrMap Knowledge -> Facts -> MRhs -> Knowledge
rhsFact scalar results env rhs =
  let field x = case fact env x of
                  Exact y -> Just y
                  _ -> case x of
                         OVar (MVar _ _ SParamVal) -> if scalar then Just x else Nothing
                         _ -> Nothing
  in case rhs of
    RAtom x -> fact env x
    RCon _ t xs -> Constructed t (map field xs)
    RCall fn _ -> case smLookup fn results of { Just k -> k; Nothing -> Varying }
    _ -> Varying

-- Summaries only describe calls in the original, verified program. Unknown
-- incoming edges (entry points, exports, workers) invalidate all arguments.
-- Reassignment in a loop and unmodelled joins lose facts conservatively.
collectCalls :: [Str] -> [MFun] -> Calls
collectCalls external fs =
  let record fn env (args, results) s =
        case s of
          SSet _ (RCall name xs) ->
            let ks = map (fact env) xs
                merged = case smLookup name args of
                           Just old -> zipWith meetFact old ks
                           Nothing -> ks
            in (smInsert name merged args, results)
          SReturn op ->
            let k = fact env op
                result = case smLookup fn results of
                           Just old -> meetFact old k
                           Nothing -> k
            in (args, smInsert fn result results)
          SIf _ t e -> walk fn env (walk fn env (args, results) t) e
          SSwitch _ alts def ->
            foldl (\a (_, bs) -> walk fn env a bs) (walk fn env (args, results) def) alts
          SLoop bs -> walk fn smEmpty (args, results) bs
          SRegion _ _ bs -> walk fn env (args, results) bs
          _ -> (args, results)
      walk _ _ acc [] = acc
      walk fn env acc (s:ss) =
        let next = case s of
                     SSet v rhs -> putFact (mvName v) (rhsFact False smEmpty env rhs) env
                     _ -> smEmpty
        in walk fn next (record fn env acc s) ss
      (args, returns) = foldl (\acc f -> walk (mfName f) smEmpty acc (mfBody f)) (smEmpty, smEmpty) fs
  in (foldl (\m fn -> smInsert fn [] m) args external, returns)

propagate :: Calls -> Bool -> Bool -> MFun -> MFun
propagate (params, results) fold scalar fn =
  let initial = case smLookup (mfName fn) params of
                  Nothing -> smEmpty
                  Just ks -> foldl (\m (p, k) -> putFact (mvName p) k m) smEmpty (zip (mfParams fn) ks)
      simplify env rhs =
        case rhs of
          RPrim p xs -> if fold then foldInteger p xs else rhs
          RTag x -> case fact env x of
                      Constructed tag _ -> RAtom (OInt tag)
                      _ -> rhs
          RField x t i -> case fact env x of
                            Constructed tag xs ->
                              if tag == t && i >= 0 && i < length xs
                              then case nth xs i of { Just y -> RAtom y; _ -> rhs }
                              else rhs
                            _ -> rhs
          _ -> rhs
      flow env [] = ([], Just env)
      flow env (s:ss) =
        let replace = constant env
            next prefix Nothing = (prefix, Nothing)
            next prefix (Just env1) =
              let (rest, out) = flow env1 ss
              in (prefix ++ rest, out)
            selected bs = let (bs1, out) = flow env bs in next bs1 out
            refine x val = case x of
                             OVar v -> putFact (mvName v) (Exact val) env
                             _ -> env
        in case s of
          SSet v rhs ->
            let rhs1 = simplify env (mapInputs replace rhs)
                env1 = putFact (mvName v) (rhsFact scalar results env rhs1) env
                (rest, out) = flow env1 ss
            in (SSet v rhs1 : rest, out)
          SIf c t e ->
            case replace c of
              OBool b -> selected (if b then t else e)
              x -> let (yes, a) = flow (refine x (OBool True)) t
                       (no, b) = flow (refine x (OBool False)) e
                   in next [SIf x yes no] (joinFlow a b)
          SSwitch c alts def ->
            case replace c of
              OInt n -> selected (case lookup n alts of { Just bs -> bs; Nothing -> def })
              x -> let (d, start) = flow env def
                       alt (acc, joined) (k, bs) =
                         let (body, out) = flow (refine x (OInt k)) bs
                         in ((k, body) : acc, joinFlow joined out)
                       (as, end) = foldl alt ([], start) alts
                   in next [SSwitch x (reverse as) d] end
          SLoop bs -> ([SLoop (fst (flow smEmpty bs))], Nothing)
          SRegion cap dst bs ->
            let (body, out) = flow env bs
            in next [SRegion (replace cap) dst body] out
          SReturn x -> ([SReturn (replace x)], Nothing)
          SExit x -> ([SExit (replace x)], Nothing)
          SPanic x -> ([SPanic (replace x)], Nothing)
          _ -> ([s], Nothing)
  in rewriteBody (\body -> fst (flow initial body)) fn

-- A narrow allowlist, shared by CSE and DCE. Absence of IO alone is
-- insufficient: even a pure division, region, or recursive call may trap
-- or diverge. All unknown primitives, FFI, refs and channels are barriers.
data MirEffect = TotalOp | MayStop | Observable

totalPrim :: Str -> Bool
totalPrim p =
  (isWidePrim p && not (elemStr (strDrop 10 p) ["sdiv","srem","udiv","urem"])) ||
  elemStr p ["+", "-", "*", "neg", "==", "/=", "<", "<=", ">", ">=",
             "fast.andI", "fast.orI", "fast.xorI", "fast.shlI", "fast.shrI",
             "fast.ashrI", "fast.ult", "fast.ule", "fast.ugt", "fast.uge",
             "fast.intIdentity", "fast.strLen", "fast.selectInt", "fast.umulHigh",
             "fast.ctpop", "fast.cttz", "fast.ctlz"]

-- Only replace diamonds whose arms are already evaluated scalar values.
-- A call, load through a pointer or potentially trapping expression stays
-- inside its original arm.
selectInt :: [MStmt] -> [MStmt]
selectInt = map rewrite
  where
    rewrite (SIf cond [SSet a (RAtom x)] [SSet b (RAtom y)])
      | mvarEq a b && mtyEq (mvTy a) MInt = SSet a (RPrim "fast.selectInt" [cond,x,y])
    rewrite (SIf cond yes no) = SIf cond (selectInt yes) (selectInt no)
    rewrite (SSwitch x alts def) = SSwitch x (map (\(k,b) -> (k,selectInt b)) alts) (selectInt def)
    rewrite (SRegion cap dst ss) = SRegion cap dst (selectInt ss)
    rewrite (SLoop ss) = SLoop (selectInt ss)
    rewrite s = s

-- Count all definitions, including assignments on loop backedges. A
-- single-definition local depending only on values from outside the loop
-- can be speculated even on its zero-trip path iff the operation is total.
addVar :: StrMap Int -> MVar -> StrMap Int
addVar m v = smInsert (mvName v) (case smLookup (mvName v) m of { Just n -> n+1; Nothing -> 1 }) m

writes :: StrMap Int -> MStmt -> StrMap Int
writes m s =
  case s of
    SSet v _ -> addVar m v
    SIf _ t e -> foldl writes (foldl writes m t) e
    SSwitch _ as d -> foldl (\a (_,b) -> foldl writes a b) (foldl writes m d) as
    SLoop bs -> foldl writes m bs
    SRegion _ v bs -> foldl writes (addVar m v) bs
    _ -> m

hoistInvariants :: MFun -> MFun
hoistInvariants fn =
  let defs = foldl writes (foldl addVar smEmpty (mfParams fn)) (mfBody fn)
      loop bs =
        let inside = foldl writes smEmpty bs
            -- Tail calls transfer arguments through temporaries. A copy
            -- back to the same register is invariant only if it is the
            -- sole write and its temporary was defined on this path.
            copies _ saved [] = saved
            copies seen saved (s:ss) =
              case s of
                SSet v (RAtom (OVar source)) ->
                  let dst = mvName v
                      src = mvName source
                      back = smLookup dst inside == Just 1 && smLookup src defs == Just 1 &&
                             smLookup src seen == Just dst
                  in copies (smInsert dst src seen) (if back then smInsert dst () saved else saved) ss
                SIf _ t e -> copies smEmpty (copies smEmpty (copies smEmpty saved t) e) ss
                _ -> copies smEmpty saved ss
            saved = copies smEmpty smEmpty bs
            fixed (OVar v) = not (smMember (mvName v) inside) || smMember (mvName v) saved
            fixed _ = True
            split [] = ([],[])
            split (s:ss) =
              let (before,rest) = split ss
                  keep = (before,s:rest)
              in case s of
                SSet dst (RPrim p xs)
                  | smLookup (mvName dst) defs == Just 1 && totalPrim p && all fixed xs ->
                      (s:before,rest)
                SIf c t e ->
                  let (a,t1) = split t
                      (b,e1) = split e
                  in (a ++ b ++ before,SIf c t1 e1:rest)
                _ -> keep
            (pre,body) = split bs
        in pre ++ [SLoop body]
      go ss = concatMap descend ss
      descend (SIf c t e) = [SIf c (go t) (go e)]
      descend (SSwitch x as d) = [SSwitch x (map (\(k,b) -> (k,go b)) as) (go d)]
      descend (SLoop bs) = loop (go bs)
      descend (SRegion cap v bs) = [SRegion cap v (go bs)]
      descend s = [s]
  in rewriteBody go fn

rhsEffect :: StrMap MirEffect -> MRhs -> MirEffect
rhsEffect effects rhs =
  case rhs of
    RAtom _ -> TotalOp
    RPrim p _ ->
      if totalPrim p then TotalOp
      else if elemStr p ["quot", "rem", "fast.uquot", "fast.urem", "fast.strAt", "fast.strSlice"]
           then MayStop else Observable
    RCall fn _ -> case smLookup fn effects of { Just e -> e; Nothing -> Observable }
    RParallel _ _ _ _ _ -> Observable
    RCon _ _ _ -> TotalOp
    RAlloc _ _ _ -> MayStop
    RConstCell _ _ -> TotalOp
    RField x _ _ -> case operandMTy x of { MData _ -> TotalOp; _ -> MayStop }
    RTag x -> case operandMTy x of { MData _ -> TotalOp; _ -> MayStop }

-- A local value table. Kill entries on redefinition of either a source
-- or the result. Bound search and reset at joins and back edges.
type Available = [(MVar, Str, [Operand])]

usesName :: Str -> Operand -> Bool
usesName name (OVar v) = strEq name (mvName v)
usesName _ _ = False

-- In global mode copies share the representative's value number and
-- dominated branches inherit the table. Discard facts at an unknown join.
type Copies = [(Str, Operand)]

common :: Bool -> Available -> Copies -> [MStmt] -> [MStmt]
common _ _ _ [] = []
common global avail copies (s:ss) =
  let reset = common global [] []
      descend = if global then common global avail copies else reset
      after stmt = stmt : reset ss
      canonical x =
        case x of
          OVar v -> case lookup (mvName v) copies of { Just rep -> rep; Nothing -> x }
          _ -> x
  in case s of
    SSet v rhs ->
      let name = mvName v
          keep (u, _, xs) = not (strEq name (mvName u) || any (usesName name) xs)
          clean = filter keep avail
          remaining = filter (\(k, x) -> not (strEq k name || usesName name x)) copies
          emit rhs1 table =
            let aliases =
                  case rhs1 of
                    RAtom x | global && not (usesName name (canonical x)) ->
                      (name, canonical x) : take 15 remaining
                    _ -> remaining
            in SSet v rhs1 : common global table aliases ss
      in case rhs of
        RPrim p ops | totalPrim p ->
          let xs = if global then map canonical ops else ops
              findValue [] = emit rhs ((v, p, xs) : take 15 clean)
              findValue ((u, q, ys):rest) =
                if strEq p q && mtyEq (mvTy v) (mvTy u) && length xs == length ys &&
                   and (zipWith sameOperand xs ys)
                then emit (RAtom (OVar u)) clean
                else findValue rest
          in if any (usesName name) xs then emit rhs clean else findValue clean
        _ -> emit rhs clean
    SIf x yes no -> after (SIf x (descend yes) (descend no))
    SSwitch x alts def -> after (SSwitch x (map (\(k, bs) -> (k, descend bs)) alts) (descend def))
    SLoop bs -> after (SLoop (reset bs))
    SRegion cap dst bs -> after (SRegion cap dst (descend bs))
    _ -> after s

-- Inline two private, fully initialized integer vectors into a lockstep
-- scalar fold. Check the lowered producer and consumer bodies, never names.
-- Keep both reservations so that a region limit fails at the same point.
-- Only total, nonallocating producers may change evaluation order.
inlineGeneratedFolds :: Int -> [Layout] -> [MFun] -> [MFun]
inlineGeneratedFolds limit layouts fs =
  let table = smFromList (map (\f -> (mfName f,f)) fs)
      distinct [] = True
      distinct (v:vs) = all (\w -> not (strEq (mvName v) (mvName w))) vs && distinct vs
      flat (SSet _ (RPrim p [_,OInt d])) | elemStr p ["rem","quot"] && d > 0 = True
      flat (SSet _ (RPrim p _)) = totalPrim p
      flat (SSet _ (RAtom _)) = True
      flat (SReturn _) = True
      flat _ = False
      total fn = case smLookup fn table of
        Just (MFun _ [x] MInt _ body) -> mtyEq (mvTy x) MInt && all flat body
        _ -> False
      -- Match the initial copies and simultaneous back edge, including
      -- every invariant, before treating the index as a unit induction.
      counted fn arity = case smLookup fn table of
        Just (MFun _ ps _ _ body) ->
          let initial = take arity body
              vs = [v | SSet v (RAtom _) <- initial]
              initOk = equivalent initial (zipWith (\v p -> SSet v (RAtom (OVar p))) vs ps)
          in case drop arity body of
               [SLoop [SSet t (RPrim eq [OVar i,OVar n]), SIf (OVar c) [SReturn (OVar r)] work]]
                 | length ps == arity && length vs == arity && initOk && strEq eq "==" &&
                   mvarEq t c && mvarEq n (head vs) && mvarEq i (nth vs (arity-2)) &&
                   mvarEq r (last vs) && distinct (t:vs) -> Just (vs,t,work)
               _ -> Nothing
        _ -> Nothing
      carried vs next result rest =
        let args = map OVar (take (length vs-2) vs ++ [next,result])
        in equivalent rest (fst (emitTailContinue vs args 0))
      writer fn = case counted fn 3 of
        Just (vs@[_,i,buf],t,
          SSet inc (RPrim add [OVar j,OInt 1]) : SSet x (RCall f [OVar k]) :
          SSet out (RPrim poke [OVar b,OVar l,OVar y]) : rest)
          | strEq add "+" && strEq poke "fast.listPoke" && all (mvarEq i) [j,k,l] &&
            mvarEq buf b && mvarEq x y && distinct (t:inc:x:out:vs) &&
            carried vs inc out rest && total f -> Just f
        _ -> Nothing
      producer fn = case smLookup fn table of
        Just (MFun _ [n] _ _ [SSet a (RPrim lt [OVar n1,OInt 0]), SIf (OVar b) _
          [SSet c (RPrim eq [OVar n2,OInt 0]), SIf (OVar d) _
            [SSet buf (RPrim alloc [OVar n3]), SSet v (RCall fill [OVar n4,OInt 0,OVar xs]),
             SReturn (OVar r)]]])
          | strEq lt "<" && strEq eq "==" && strEq alloc "fast.listAlloc" &&
            all (mvarEq n) [n1,n2,n3,n4] && mvarEq a b && mvarEq c d &&
            mvarEq buf xs && mvarEq v r && distinct [n,a,c,buf,v] -> writer fill
        _ -> Nothing
      consumer fn = case counted fn 5 of
        Just (vs@[_,a,b,i,s],t,
          SSet inc (RPrim plus [OVar j,OInt 1]) :
          SSet x (RPrim readA [OVar a1,OVar ia]) : SSet y (RPrim readB [OVar b1,OVar ib]) :
          SSet z (RPrim combine [OVar x1,OVar y1]) :
          SSet v (RPrim step [OVar s1,OVar z1]) : rest)
          | strEq plus "+" && all (\p -> strEq p "fast.packedAt") [readA,readB] &&
            all (mvarEq i) [j,ia,ib] && all (\(p,q) -> mvarEq p q)
              [(a,a1),(b,b1),(x,x1),(y,y1),(s,s1),(z,z1)] &&
            distinct (t:inc:x:y:z:v:vs) && carried vs inc v rest &&
            all (\p -> elemStr p ["+","-","*","fast.andI","fast.orI","fast.xorI"]) [combine,step] ->
              Just (combine,step)
        _ -> Nothing
      -- A newtype projection can remain a call on its first specialization.
      -- Collapse it only for matching. Keep the exact original slow path.
      identityCall fn = case smLookup fn table of
        Just (MFun _ [v] _ _ [SReturn (OVar w)]) -> mvarEq v w
        _ -> False
      view (SSet tmp rhs : SSet out (RCall fn [OVar arg]) : rest)
        | mvarEq tmp arg && identityCall fn = SSet out rhs : view rest
      view (s:ss) = s : view ss
      view [] = []
      change original@(MFun name ps MInt True body) | length (take 7 body) <= 6 = case view body of
       [SSet a (RCall first [n]), SSet b (RCall second [n1]),
        SSet result (RCall fold [n2,OVar a1,OVar b1,OInt 0,seed]), SReturn (OVar r)]
        | sameOperand n n1 && sameOperand n n2 && mvarEq a a1 && mvarEq b b1 &&
          mvarEq result r && distinct (a:b:result:ps) ->
          case (producer first,producer second,consumer fold) of
            (Just f,Just g,Just (op,step)) ->
              let new label ty = MVar (strAppend "stream_" label) ty SReg
                  positive = new "positive" MBool
                  done = new "done" MBool
                  int key = new key MInt
                  i = int "i"
                  s = int "s"
                  x = int "x"
                  y = int "y"
                  z = int "z"
                  loop = [SSet x (RCall f [OVar i]), SSet y (RCall g [OVar i]),
                          SSet z (RPrim op [OVar x,OVar y]), SSet s (RPrim step [OVar s,OVar z]),
                          SSet i (RPrim "+" [OVar i,OInt 1]), SContinue]
                  fast = [SSet a (RPrim "fast.listAlloc" [n]), SSet b (RPrim "fast.listAlloc" [n]),
                          SSet i (RAtom (OInt 0)), SSet s (RAtom seed),
                          SLoop [SSet done (RPrim "==" [OVar i,n]),
                                 SIf (OVar done) [SReturn (OVar s)] loop]]
                  candidate = MFun name ps MInt True
                    [SSet positive (RPrim ">" [n,OInt 0]), SIf (OVar positive) fast body]
              in if funFrameBytes layouts candidate <= limit then candidate else original
            _ -> original
       _ -> original
      change f = f
  in map change fs

-- Expose the straight-line operations in a private Ref action hidden
-- behind specialized bind workers. Substitute evaluated operands only.
-- Keep the original region boundary, evaluate each RHS once in order,
-- and never move an operation across a branch, trap or nested region.
-- Placement still requires the independent fit and confinement checks.
exposeCells :: Int -> [Layout] -> [MFun] -> [MFun]
exposeCells limit ls fs =
  let table = smFromList [(mfName f,f) | f <- fs, mfInRegion f]
      prefix = "local_cell_"
      scalar MInt = True
      scalar MBool = True
      scalar MUnit = True
      scalar (MRef MInt) = True
      scalar _ = False
      resolve env (OVar v) = case smLookup (mvName v) env of
        Just value -> value
        Nothing -> die "internal error: unbound cell worker operand"
      resolve env op = op
      call g args state = case smLookup g table of
        Just (MFun _ ps ret _ body) | scalar ret && all (\p -> scalar (mvTy p)) ps ->
          expand (smFromList (zip (map mvName ps) args)) state body
        _ -> Nothing
      expand env (fuel,rev,hasCell) body =
        if fuel == 0 then Nothing else case body of
          [SReturn x] -> Just (resolve env x,(fuel-1,rev,hasCell))
          SSet v rhs:rest | scalar (mvTy v) ->
            let next value state = expand (smInsert (mvName v) value env) state rest
                spent = (fuel-1,rev,hasCell)
            in case mapInputs (resolve env) rhs of
              RCall g xs -> case call g xs spent of
                Just (value,state) -> next value state
                _ -> Nothing
              RAtom a -> next a spent
              r@(RPrim p _) | totalPrim p || elemStr p ["fast.newRef","fast.readRef","fast.writeRef"] ->
                let dst = MVar (strAppend prefix (showInt fuel)) (mvTy v) SReg
                in next (OVar dst) (fuel-1,SSet dst r:rev,hasCell || strEq p "fast.newRef")
              _ -> Nothing
          _ -> Nothing
      rewrite f@(MFun name ps ret reg [SRegion cap@(OInt n) dst [SSet v (RCall g xs)],SReturn result])
        | n >= 8 && mvarEq dst v && mtyEq (mvTy v) MInt &&
          not (any (\x -> strStartsWith prefix (mvName x)) (dst:ps)) =
            case call g xs (48,[],False) of
              Just (value,(_,rev,True)) ->
                let body = reverse (SSet dst (RAtom value):rev)
                    fn = MFun name ps ret reg [SRegion cap dst body,SReturn result]
                in if funFrameBytes ls fn + 8 <= limit then fn else f
              _ -> f
      rewrite f = f
  in map rewrite fs

-- Only inline total scalar leaves that replace a call with at most one
-- statement and introduce no locals. Loop sites have higher dynamic weight.
-- Duplicating a many-caller leaf is reserved for shape information that can
-- expose a constant or a field to the following pass.
inlineSmall :: [MFun] -> [MFun]
inlineSmall fs =
  let candidate m f =
        let accept rhs = case rhsEffect smEmpty rhs of
                           TotalOp -> smInsert (mfName f) (mfParams f, rhs) m
                           _ -> m
        in if not (isScalarMTy (mfRet f)) then m
           else case mfBody f of
             [SReturn x] -> accept (RAtom x)
             [SSet v rhs, SReturn (OVar u)] | mvarEq v u -> accept rhs
             _ -> m
      leaves = foldl candidate smEmpty fs
      count m s =
        case s of
          SSet _ (RCall fn _) | smMember fn leaves ->
            smInsert fn (case smLookup fn m of { Just n -> n + 1; Nothing -> 1 }) m
          SIf _ t e -> foldl count (foldl count m t) e
          SSwitch _ alts def -> foldl (\a (_, bs) -> foldl count a bs) (foldl count m def) alts
          SLoop bs -> foldl count m bs
          SRegion _ _ bs -> foldl count m bs
          _ -> m
      sites = foldl (\m f -> foldl count m (mfBody f)) smEmpty fs
      shaped (OVar v) = not (isScalarMTy (mvTy v))
      shaped _ = True
      apply hot s =
        let block = map (apply hot)
        in case s of
          SSet dst (RCall fn xs) ->
            case smLookup fn leaves of
              Just (ps, rhs) ->
                let n = case smLookup fn sites of { Just k -> k; Nothing -> 0 }
                    replace (OVar v) =
                      case lookup (mvName v) (zip (map mvName ps) xs) of
                        Just x -> x
                        Nothing -> die "internal error: free variable in MIR leaf"
                    replace x = x
                in if hot || n <= 2 || (n <= 8 && any shaped xs)
                   then SSet dst (mapInputs replace rhs) else s
              Nothing -> s
          SIf x t e -> SIf x (block t) (block e)
          SSwitch x as d -> SSwitch x (map (\(k, bs) -> (k, block bs)) as) (block d)
          SLoop bs -> SLoop (map (apply True) bs)
          SRegion cap dst bs -> SRegion cap dst (block bs)
          _ -> s
  in map (rewriteBody (map (apply False))) fs

combineEffects :: MirEffect -> MirEffect -> MirEffect
combineEffects Observable _ = Observable
combineEffects _ Observable = Observable
combineEffects MayStop _ = MayStop
combineEffects _ MayStop = MayStop
combineEffects _ _ = TotalOp

bodyEffect :: StrMap MirEffect -> [MStmt] -> MirEffect
bodyEffect effects body =
  let block = bodyEffect effects
      effect s =
        case s of
          SSet _ rhs -> rhsEffect effects rhs
          SIf _ t e -> combineEffects (block t) (block e)
          SSwitch _ alts def -> foldl (\a (_, bs) -> combineEffects a (block bs)) (block def) alts
          SLoop bs -> combineEffects MayStop (block bs)
          SContinue -> MayStop
          SRegion _ _ bs -> combineEffects MayStop (block bs)
          SReturn _ -> TotalOp
          SExit _ -> Observable
          _ -> MayStop
      go acc [] = acc
      go Observable _ = Observable
      go acc (s:ss) = go (combineEffects acc (effect s)) ss
  in go TotalOp body

-- Starting with no proof of totality keeps cycles and unknown callees
-- observable. Two sweeps in opposite orders cover direct and forward calls.
functionEffects :: [MFun] -> StrMap MirEffect
functionEffects fs =
  let summarize m f = smInsert (mfName f) (bodyEffect m (mfBody f)) m
  in foldl summarize (foldl summarize smEmpty fs) (reverse fs)

-- Include back edges, region results and all exits.
reads :: StrMap Int -> MStmt -> StrMap Int
reads m s =
  let use a (OVar v) = addVar a v
      use a _ = a
  in case s of
    SSet _ rhs -> foldl use m (rhsOperands rhs)
    SIf x t e -> foldl reads (foldl reads (use m x) t) e
    SSwitch x alts def -> foldl (\a (_, bs) -> foldl reads a bs) (foldl reads (use m x) def) alts
    SLoop bs -> foldl reads m bs
    SRegion cap dst bs -> foldl reads (use (use m cap) (OVar dst)) bs
    SReturn x -> use m x
    SExit x -> use m x
    SPanic x -> use m x
    _ -> m

eliminateDead :: [MFun] -> [MFun]
eliminateDead fs =
  let effects = functionEffects fs
      sweep body =
        let used = foldl reads smEmpty body
            go [] = []
            go (s:ss) =
              let rest = go ss
              in case s of
                SSet v rhs | not (smMember (mvName v) used) ->
                  case rhsEffect effects rhs of { TotalOp -> rest; _ -> s : rest }
                SIf x t e -> SIf x (go t) (go e) : rest
                SSwitch x as d -> SSwitch x (map (\(k, bs) -> (k, go bs)) as) (go d) : rest
                SLoop bs -> SLoop (go bs) : rest
                SRegion cap v bs -> SRegion cap v (go bs) : rest
                _ -> s : rest
        in go body
  in map (rewriteBody (\body -> sweep (sweep body))) fs

-- A contiguous run of single-assignment scalars cannot clobber its own
-- inputs. Stop at every write to a shared slot, partial operation, region,
-- loop or observable effect. Move a definition only if all of its reads
-- occur in one arm. Visiting consumers first also moves their dependencies
-- without duplicating work or changing the order of the moved statements.
sinkBranches :: Bool -> [MFun] -> [MFun]
sinkBranches products fs =
  let effects = functionEffects fs
      branch (SIf _ _ _) = True
      branch (SSwitch _ _ _) = True
      branch (SLoop bs) = any branch bs
      branch (SRegion _ _ bs) = any branch bs
      branch _ = False
      transform fn =
        if not (any branch (mfBody fn)) then fn else
        let defs = foldl writes (foldl addVar smEmpty (mfParams fn)) (mfBody fn)
            uses = foldl reads smEmpty (mfBody fn)
            movable v rhs = (storageEq (mvSt v) SReg || (products && storageEq (mvSt v) SSlot)) && smLookup (mvName v) defs == Just 1 &&
                            case rhsEffect effects rhs of { TotalOp -> True; _ -> False }
            arm [] bs = ([], bs)
            arm pending bs =
              let split left right local [] = (reverse left, right)
                  split left right local (s:ss) =
                    case s of
                      SSet v _ ->
                        let key = mvName v
                        in if smMember key local && smLookup key local == smLookup key uses
                           then split left (s:right) (reads local s) ss
                           else split (s:left) right local ss
                      _ -> die "internal error: unexpected statement in sink"
              in split [] bs (foldl reads smEmpty bs) pending
            block depth bs =
              if depth == 0 then bs else
              let descend = block (depth-1)
                  cases ps [] = (ps, [])
                  cases ps ((k,b):more) =
                    let (rest, b1) = arm ps b
                        (left, others) = cases rest more
                    in (left, (k, descend b1):others)
                  go ps [] = reverse ps
                  go ps (s:ss) =
                    let emit kept stmt = reverse kept ++ (stmt : go [] ss)
                    in case s of
                      SSet v rhs | movable v rhs -> go (s:ps) ss
                      SIf x t e ->
                        let (rest, t1) = arm ps t
                            (left, e1) = arm rest e
                        in emit left (SIf x (descend t1) (descend e1))
                      SSwitch x alts def ->
                        let (rest, d) = arm ps def
                            (left, arms) = cases rest alts
                        in emit left (SSwitch x arms (descend d))
                      SLoop body -> emit ps (SLoop (descend body))
                      SRegion cap v body -> emit ps (SRegion cap v (descend body))
                      _ -> emit ps s
              in go [] bs
        in rewriteBody (block 16) fn
  in map transform fs
