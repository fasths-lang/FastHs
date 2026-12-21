module Fhs.MirFunctions where
import Fhs.Util
import Fhs.StrMap
import Fhs.Types
import Fhs.Mir
import Fhs.MirCheck (mtyListEq)

sameOperand :: Operand -> Operand -> Bool
sameOperand (OVar a) (OVar b) = mvarEq a b
sameOperand (OInt a) (OInt b) = a == b
sameOperand (OBool a) (OBool b) = a == b
sameOperand (OFloat wa a) (OFloat wb b) = fpBits wa == fpBits wb && a == b
sameOperand OUnit OUnit = True
sameOperand _ _ = False

mapInputs :: (Operand -> Operand) -> MRhs -> MRhs
mapInputs f rhs =
  case rhs of
    RAtom x -> RAtom (f x)
    RPrim p xs -> RPrim p (map f xs)
    RCall fn xs -> RCall fn (map f xs)
    RParallel mode fn w n xs -> RParallel mode fn (f w) (f n) (map f xs)
    RCon l t xs -> RCon l t (map f xs)
    RAlloc l t xs -> RAlloc l t (map f xs)
    RConstCell _ _ -> rhs
    RField x t i -> RField (f x) t i
    RTag x -> RTag (f x)

-- Rename values and direct calls. Worker names and external symbols are
-- roots and never participate in equivalence-class substitution.
renameBlock :: (MVar -> MVar) -> (Str -> Str) -> [MStmt] -> [MStmt]
renameBlock var call ss =
  let value (OVar v) = OVar (var v)
      value x = x
      rhs r = case mapInputs value r of
                RCall name args -> RCall (call name) args
                other -> other
      block = renameBlock var call
      go (SSet v r) = SSet (var v) (rhs r)
      go (SIf x t e) = SIf (value x) (block t) (block e)
      go (SSwitch x alts d) = SSwitch (value x) (map (\(k,b) -> (k,block b)) alts) (block d)
      go (SLoop b) = SLoop (block b)
      go (SRegion x v b) = SRegion (value x) (var v) (block b)
      go (SReturn x) = SReturn (value x)
      go (SExit x) = SExit (value x)
      go (SPanic x) = SPanic (value x)
      go s = s
  in map go ss

sameSignature :: MFun -> MFun -> Bool
sameSignature f g =
  mfInRegion f == mfInRegion g && mtyEq (mfRet f) (mfRet g) &&
  mtyListEq (map mvTy (mfParams f)) (map mvTy (mfParams g))

-- Compare exact, alpha-renamed bodies. In particular equal signatures or
-- instruction counts are insufficient. Skip embedded strings, scopes,
-- allocations and parallel sites rather than using a lossy printed key.
equivalent :: [MStmt] -> [MStmt] -> Bool
equivalent [] [] = True
equivalent (a:as) (b:bs) =
  let args xs ys = length xs == length ys && and (zipWith sameOperand xs ys)
      same (RAtom x) (RAtom y) = sameOperand x y
      same (RPrim p xs) (RPrim q ys) = strEq p q && args xs ys
      same (RCall p xs) (RCall q ys) = strEq p q && args xs ys
      same (RCon i t xs) (RCon j u ys) = i == j && t == u && args xs ys
      same (RTag x) (RTag y) = sameOperand x y
      same (RField x t i) (RField y u j) = t == u && i == j && sameOperand x y
      same _ _ = False
      ok = case (a,b) of
        (SSet x r,SSet y s) -> mvarEq x y && same r s
        (SReturn x,SReturn y) -> sameOperand x y
        (SIf x t e,SIf y u f) -> sameOperand x y && equivalent t u && equivalent e f
        (SLoop x,SLoop y) -> equivalent x y
        (SContinue,SContinue) -> True
        _ -> False
  in ok && equivalent as bs
equivalent _ _ = False

mergeFunctions :: [Str] -> [MFun] -> [MFun]
mergeFunctions roots functions =
  let public = smFromList (map (\x -> (x,())) roots)
      visit (seen,aliases) f =
        if smMember (mfName f) public || length (mfBody f) > 32 then (seen,aliases)
        else
          let vars = mfParams f ++ collectLocals (mfBody f)
              names = smFromList (map (\(i,v) -> (mvName v,showInt i)) (zipIdx vars))
              var (MVar n t s) = case smLookup n names of
                Just label -> MVar label t s
                Nothing -> die "unbound value in specialization"
              body = renameBlock var id (mfBody f)
              bucket = strJoin "/" [showMTy (mfRet f),showInt (length vars),showInt (length body),
                                    strJoin "," (map (showMTy . mvTy) (mfParams f))]
              prior = case smLookup bucket seen of { Just xs -> xs; Nothing -> [] }
              match [] = (smInsert bucket ((f,body):take 15 prior) seen,aliases)
              match ((g,other):xs) =
                if sameSignature f g && equivalent body other
                then (seen,smInsert (mfName f) (mfName g) aliases)
                else match xs
          in match prior
      (_,redirects) = foldl visit (smEmpty,smEmpty) functions
      rename n = case smLookup n redirects of { Just other -> other; Nothing -> n }
      rewrite (MFun n ps t reg body) = MFun n ps t reg (renameBlock id rename body)
  in [rewrite f | f <- functions, not (smMember (mfName f) redirects)]

-- Only direct tail edges can become state changes. A nested region must
-- finish its cleanup, and an existing loop owns its continue statements.
tailEdges :: [MStmt] -> [Str]
tailEdges [SSet v (RCall name _),SReturn (OVar w)] | mvarEq v w = [name]
tailEdges (SIf _ a b:ss) = tailEdges a ++ tailEdges b ++ tailEdges ss
tailEdges (SSwitch _ alts d:ss) = concatMap (\(_,b) -> tailEdges b) alts ++ tailEdges d ++ tailEdges ss
tailEdges (_:ss) = tailEdges ss
tailEdges [] = []

-- Compute a bounded strongly connected component on matching signatures.
-- If exploration encounters a large component, retain ordinary calls.
mutualLoops :: Int -> [Layout] -> [MFun] -> [MFun]
mutualLoops limit layouts functions =
  let table = smFromList (map (\f -> (mfName f,f)) functions)
      edges = smFromList (map (\f -> (mfName f,tailEdges (mfBody f))) functions)
      successors name = case smLookup name edges of { Just xs -> xs; Nothing -> [] }
      group root =
        let reach seen [] = seen
            reach seen (x:xs) =
              if length seen > 16 then []
              else if elemStr x seen then reach seen xs
              else case smLookup x table of
                Just f | sameSignature f root -> reach (x:seen) (successors x ++ xs)
                _ -> reach seen xs
            names = reach [] [mfName root]
            back active =
              let more = [n | n <- names, not (elemStr n active), any (\x -> elemStr x active) (successors n)]
              in if null more then active else back (more ++ active)
            component = back [mfName root]
        in [f | n <- component, Just f <- [smLookup n table]]
      add (done,extra) fn =
        if smMember (mfName fn) done || null (successors (mfName fn)) ||
           not (all (\v -> isScalarMTy (mvTy v)) (mfParams fn) && isScalarMTy (mfRet fn))
        then (done,extra)
        else
          let members = group fn
              (driver,wrappers) = stateMachine members
              insert m f = smInsert (mfName f) f m
          in if length members < 2 || length members > 8 || any (\f -> smMember (mfName f) done) members ||
                not (null (parallelSites members)) || smMember (mfName driver) table ||
                funFrameBytes layouts driver > limit
             then (done,extra) else (foldl insert done wrappers,driver:extra)
      (changed,added) = foldl add (smEmpty,[]) functions
      replace f = case smLookup (mfName f) changed of { Just g -> g; Nothing -> f }
  in map replace functions ++ reverse added

stateMachine :: [MFun] -> (MFun,[MFun])
stateMachine members =
  let first = head members
      name = strAppend "mutual_" (mfName first)
      ret = mfRet first
      tagged = zipIdx members
      cases = smFromList (map (\(i,f) -> (mfName f,i)) tagged)
      state = MVar "state" MInt SParamVal
      params = state : mfParams first
      slots = map (\(i,v) -> MVar (strAppend "arg" (showInt i)) (mvTy v) SReg) (zipIdx params)
      initial = zipWith (\dst src -> SSet dst (RAtom (OVar src))) slots params
      transition [SSet v (RCall target xs), SReturn (OVar w)] | mvarEq v w =
        case smLookup target cases of
          Just tag -> fst (emitTailContinue slots (OInt tag:xs) 0)
          Nothing -> [SSet v (RCall target xs), SReturn (OVar w)]
      transition (SIf x a b:ss) = SIf x (transition a) (transition b) : transition ss
      transition (SSwitch x alts d:ss) =
        SSwitch x (map (\(k,b) -> (k,transition b)) alts) (transition d) : transition ss
      transition (s:ss) = s:transition ss
      transition [] = []
      branch (i,f) =
        let mapping = smFromList (zip (map mvName (mfParams f)) (tail slots))
            rename (MVar n t s) = case smLookup n mapping of
              Just v -> v
              Nothing -> MVar (strConcat ["state",showInt i,"_",n]) t s
        in (i, transition (renameBlock rename id (mfBody f)))
      body = SSwitch (OVar (head slots)) (map branch tagged) [STrap "invalid tail state"]
      driver = MFun name params ret (mfInRegion first) (initial ++ [SLoop [body]])
      wrapper (i,f) =
        let result = MVar "result" ret SReg
            call = RCall name (OInt i:map OVar (mfParams f))
        in MFun (mfName f) (mfParams f) ret (mfInRegion f) [SSet result call,SReturn (OVar result)]
  in (driver,map wrapper tagged)
