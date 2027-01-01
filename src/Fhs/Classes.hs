module Fhs.Classes where
import Fhs.Util
import Fhs.StrMap
import Fhs.IntMap
import Fhs.Syntax
import Fhs.Types
import Fhs.Derive (DerivedInstance)

-- Method names are canonical. The first k quantified variables of a method
-- scheme are always the k class parameters in declaration order.
-- ClassInfo loc params funDeps closedSupers methodSigs defaultEqns
data ClassInfo = ClassInfo SLoc [Str] [([Int], [Int])] [Pred] (StrMap Scheme) (StrMap [Decl])
-- InstanceInfo loc headTys context methodEqns
data InstanceInfo = InstanceInfo SLoc [Ty] [Pred] (StrMap [Decl])
-- Class declarations, instances by class, and the owner of each method.
data ClassEnv = ClassEnv (StrMap ClassInfo) (StrMap [InstanceInfo]) (StrMap Str)

emptyClassEnv :: ClassEnv
emptyClassEnv = ClassEnv smEmpty smEmpty smEmpty

getClass :: SLoc -> Str -> StrMap ClassInfo -> ClassInfo
getClass loc cls classes =
  case smLookup cls classes of
    Just info -> info
    Nothing   -> dieLoc loc (strAppend "unknown class: " cls)

ciParams :: ClassInfo -> [Str]
ciParams (ClassInfo _ ps _ _ _ _) = ps

ciFunDeps :: ClassInfo -> [([Int], [Int])]
ciFunDeps (ClassInfo _ _ fds _ _ _) = fds

paramIndexOf :: SLoc -> [Str] -> Str -> Int
paramIndexOf loc params v =
  let go _ [] = dieLoc loc (strAppend "unknown class parameter in functional dependency: " v)
      go i (p:ps) = if strEq p v then i else go (i + 1) ps
  in go 0 params

methodEquations :: StrMap Scheme -> [Decl] -> StrMap [Decl]
methodEquations sigs ds =
  let add d@(DEqn loc nm ps _) m =
        if not (smMember nm sigs) then dieLoc loc (strAppend "unknown method in class or instance: " nm)
        else case smLookup nm m of
               Nothing -> smInsert nm [d] m
               Just eqns -> if null ps then dieLoc loc (strAppend "duplicate method binding: " nm)
                            else smInsert nm (d : eqns) m
      add _ m = m
  in foldr add smEmpty ds

collectClass :: TypeEnv -> StrMap ClassInfo -> Decl -> StrMap ClassInfo
collectClass te classes (DClass loc ctx cls params rawFds members) =
  let checkParamDup [] _ = ()
      checkParamDup (v:vs) seen =
        if elemStr v seen then dieLoc loc (strAppend "duplicate class parameter: " v)
        else checkParamDup vs (v : seen)
      _ = checkParamDup params []
      fds = map (\(ls, rs) -> (map (paramIndexOf loc params) ls, map (paramIndexOf loc params) rs)) rawFds
      superPreds = contextPreds te params ctx
      addSig m (DSig l names ps pt) =
        let Scheme vs preds ty = ptypeToScheme l te ps pt
            extraVs = filter (\v -> not (elemStr v params)) vs
            sig = Scheme (params ++ extraVs) (IsIn cls (map TVar params) : preds) ty
            insert acc nm = if smMember nm acc then dieLoc l (strAppend "duplicate method: " nm)
                            else smInsert nm sig acc
        in if any (\p -> elemStr p vs) params then foldl insert m names
           else dieLoc l "class parameter must occur in the method type"
      addSig m _ = m
      sigs = foldl addSig smEmpty members
  in smInsert cls (ClassInfo loc params fds superPreds sigs (methodEquations sigs members)) classes
collectClass _ classes _ = classes

-- =========================================================================
-- Kind Inference & Checking (Haskell 2010 HKT)
-- =========================================================================

data KindState = KindState (IntMap Kind) Int

freshKMeta :: KindState -> (Kind, KindState)
freshKMeta (KindState s n) = (KMeta n, KindState s (n + 1))

freshKMetas :: Int -> KindState -> ([Kind], KindState)
freshKMetas k0 st0 =
  let go k st acc =
        if k <= 0 then (reverse acc, st)
        else let (km, st1) = freshKMeta st
             in go (k - 1) st1 (km : acc)
  in go k0 st0 []

unifyKindAt :: SLoc -> Kind -> Kind -> KindState -> KindState
unifyKindAt loc k1 k2 (KindState s n) =
  case unifyKind k1 k2 s of
    Right s' -> KindState s' n
    Left msg -> dieLoc loc (strAppend "kind mismatch: " msg)

builtinTyConKinds :: StrMap Kind
builtinTyConKinds =
  smFromList
    [ ("Int",    KStar)
    , ("AtomicWords", KStar)
    , ("Bits128", KStar)
    , ("Float",  KStar)
    , ("Double", KStar)
    , ("Bool",   KStar)
    , ("Str",    KStar)
    , ("Char",   KStar)
    , ("()",     KStar)
    , ("[]",     KArr KStar KStar)
    , ("Ref",    KArr KStar KStar)
    , ("$Effect", KArr KRow (KArr KStar KStar))
    , ("->",     KArr KStar (KArr KStar KStar))
    ]

lookupTyConKind :: SLoc -> StrMap Kind -> Str -> Kind
lookupTyConKind loc kmap c =
  case smLookup c kmap of
    Just k -> k
    Nothing ->
      case getTupleArity c of
        Just n  -> mkKArr (replicate n KStar) KStar
        Nothing -> dieLoc loc (strAppend "unknown type constructor in kind check: " c)

inferTyKind :: SLoc -> StrMap Kind -> [(Str, Kind)] -> Ty -> KindState -> (Kind, KindState)
inferTyKind loc kmap venv ty st =
  case ty of
    TVar v ->
      case lookupStr v venv of
        Just k  -> (k, st)
        Nothing -> freshKMeta st
    TMeta _ -> freshKMeta st
    TFun a b ->
      let (ka, st1) = inferTyKind loc kmap venv a st
          st2       = unifyKindAt loc ka KStar st1
          (kb, st3) = inferTyKind loc kmap venv b st2
          st4       = unifyKindAt loc kb KStar st3
      in (KStar, st4)
    TApp a b ->
      let (ka, st1)   = inferTyKind loc kmap venv a st
          (kb, st2)   = inferTyKind loc kmap venv b st1
          (kRes, st3) = freshKMeta st2
          st4         = unifyKindAt loc ka (KArr kb kRes) st3
      in (kRes, st4)
    TCon "$NamedRow" [_, inner] ->
      let (kt, s1) = inferTyKind loc kmap venv inner st
      in (KRow, unifyKindAt loc kt KRow s1)
    TCon "$RowAlias" [inner] ->
      let (kt, KindState ks n) = inferTyKind loc kmap venv inner st
      in case unifyKind kt KRow ks of
           Right ks1 -> (KRow, KindState ks1 n)
           Left msg -> dieLoc loc (strConcat ["kind mismatch: expected an effect row, got ",
                                              showKind (applyKindSubst ks kt), " (", msg, ")"])
    TCon "$RowMember" [inner] ->
      case inner of
        TCon c [] -> dieLoc loc (strAppend "unknown effect label: " (unqualName c))
        _ ->
          let (kt, KindState ks n) = inferTyKind loc kmap venv inner st
          in case unifyKind kt KRow ks of
               Right ks1 -> (KRow, KindState ks1 n)
               Left msg -> dieLoc loc (strConcat ["kind mismatch: expected an effect row, got ",
                                                  showKind (applyKindSubst ks kt), " (", msg, ")"])
    TCon c entries | strEq c "$Row" ->
      let member s (TCon tag []) | strStartsWith "$" tag && effectLabelBit (strDrop 1 tag) /= 0 = s
          member s tailTy =
            let (kt, s1) = inferTyKind loc kmap venv tailTy s
            in unifyKindAt loc kt KRow s1
      in (KRow, foldl member st entries)
    TCon c args ->
      let kHead = lookupTyConKind loc kmap c
          applyArgs kf [] s = (kf, s)
          applyArgs kf (arg:rest) s =
            let (ka, s1)   = inferTyKind loc kmap venv arg s
                (kRes, s2) = freshKMeta s1
                s3         = unifyKindAt loc kf (KArr ka kRes) s2
            in applyArgs kRes rest s3
      in applyArgs kHead args st

checkPredKind :: SLoc -> StrMap Kind -> StrMap [Kind] -> [(Str, Kind)] -> Pred -> KindState -> KindState
checkPredKind loc kmap clsKs venv (IsIn cls tys) st =
  if strEq cls "$Subset" then
    case tys of
      [r1, r2] ->
        let (k1, st1) = inferTyKind loc kmap venv r1 st
            st2 = unifyKindAt loc k1 KRow st1
            (k2, st3) = inferTyKind loc kmap venv r2 st2
        in unifyKindAt loc k2 KRow st3
      _ -> dieLoc loc "Subset expects two effect row arguments"
  else if strEq cls "$Has" || strEq cls "$Lacks" then
    case tys of
      [TCon lbl [], r] | strStartsWith "$" lbl && effectLabelBit (strDrop 1 lbl) /= 0 ->
        let (kr, st1) = inferTyKind loc kmap venv r st
        in unifyKindAt loc kr KRow st1
      _ -> dieLoc loc (strAppend (strDrop 1 cls) " expects a capability label and an effect row")
  else if any (\t -> elemStr "$Effect" (collectTConNames t)) tys
  then dieLoc loc "Effect cannot determine a class constraint"
  else if strEq cls "~" then
    case tys of
      [t1, t2] ->
        let (k1, st1) = inferTyKind loc kmap venv t1 st
            (k2, st2) = inferTyKind loc kmap venv t2 st1
        in unifyKindAt loc k1 k2 st2
      _ -> dieLoc loc "type equality (~) expects exactly two type arguments"
  else case smLookup cls clsKs of
    Nothing -> dieLoc loc (strAppend "unknown class: " cls)
    Just expectedKs ->
      if length tys /= length expectedKs
      then dieLoc loc (strConcat ["wrong number of type arguments for class ", cls,
                                  ": expected ", showInt (length expectedKs),
                                  ", got ", showInt (length tys)])
      else
        let go [] [] s = s
            go (t:ts) (ek:eks) s =
              let (kt, s1) = inferTyKind loc kmap venv t s
                  s2       = unifyKindAt loc kt ek s1
              in go ts eks s2
            go _ _ s = s
        in go tys expectedKs st

-- Local signatures and annotations are not members of the module's
-- top-level declaration list. Check them before inference too, including
-- dead bindings. Visible type applications can have higher kind.
localTypeAnnotations :: [Decl] -> [Decl]
localTypeAnnotations ds =
  let top acc (DClass _ _ _ _ _ members) = foldl binding acc members
      top acc (DInstance _ _ _ _ members) = foldl binding acc members
      top acc d = binding acc d
      binding acc (DEqn _ _ ps r) = rhs (foldl pat acc ps) r
      binding acc (DPatBind _ p r) = rhs (pat acc p) r
      binding acc _ = acc
      local acc d@(DSig _ _ _ _) = d : acc
      local acc d = binding acc d
      rhs acc (Rhs _ rs wh) = foldl guarded (foldl local acc wh) rs
      guarded acc (GuardedRhs _ guards e) = expr (foldl stmt acc guards) e
      alt acc (Alt _ p rs wh) = foldl guarded (foldl local (pat acc p) wh) rs
      stmt acc (SBind _ p e) = expr (pat acc p) e
      stmt acc (SLet _ bs) = foldl local acc bs
      stmt acc (SExpr _ e) = expr acc e
      pat acc p =
        case p of
          PSig l inner t -> pat (DSig l [] [] t : acc) inner
          PCon _ _ ps -> foldl pat acc ps
          PRec _ _ fs _ -> foldl (\a (_, _, field) -> pat a field) acc fs
          PInfix _ a _ b -> pat (pat acc a) b
          PAs _ _ inner -> pat acc inner
          PTuple _ ps -> foldl pat acc ps
          PList _ ps -> foldl pat acc ps
          PParen _ inner -> pat acc inner
          _ -> acc
      expr acc e =
        case e of
          ESig l inner t -> expr (DSig l [] [] t : acc) inner
          ETypeApp _ f (PTWild _) -> expr acc f
          ETypeApp l f t -> expr (DType l "" [] t : acc) f
          EApp _ f a -> expr (expr acc f) a
          ELam _ ps b -> expr (foldl pat acc ps) b
          ELet _ bs b -> expr (foldl local acc bs) b
          EIf _ c a b -> expr (expr (expr acc c) a) b
          EMultiIf _ rs -> foldl guarded acc rs
          ECase _ sc as -> foldl alt (expr acc sc) as
          EDo _ ss -> foldl stmt acc ss
          ETuple _ es -> foldl expr acc es
          EList _ es -> foldl expr acc es
          EListComp _ b ss -> expr (foldl stmt acc ss) b
          EEnumFromTo _ a b -> expr (expr acc a) b
          EEnumFromThenTo _ a b c -> expr (expr (expr acc a) b) c
          ENeg _ inner -> expr acc inner
          ESectL _ a _ -> expr acc a
          ESectR _ _ b -> expr acc b
          EParen _ inner -> expr acc inner
          ERecCon _ _ fs _ -> foldl (\a (_, _, field) -> expr a field) acc fs
          ERecUpd _ base fs -> foldl (\a (_, _, field) -> expr a field) (expr acc base) fs
          _ -> acc
  in reverse (foldl top [] ds)

checkKinds :: TypeEnv -> [Decl] -> (StrMap Kind, StrMap [Kind])
checkKinds te ds =
  let -- 1. Assign fresh parameter kinds to all data, newtype, and class declarations
      seedDecl (kmap, cks, st) d =
        case d of
          DData _ _ nm vs _ _ ->
            let (pks, st1) = freshKMetas (length vs) st
            in (smInsert nm (mkKArr pks KStar) kmap, cks, st1)
          DNewtype _ _ nm vs _ _ ->
            let (pks, st1) = freshKMetas (length vs) st
            in (smInsert nm (mkKArr pks KStar) kmap, cks, st1)
          DClass _ _ cls params _ _ ->
            let (pks, st1) = freshKMetas (length params) st
            in (kmap, smInsert cls pks cks, st1)
          _ -> (kmap, cks, st)
      (kmap0, cks0, st0) = foldl seedDecl (builtinTyConKinds, smEmpty, KindState imEmpty 0) ds
      splitParamKs 0 _ = []
      splitParamKs n (KArr a b) = a : splitParamKs (n - 1) b
      splitParamKs _ _ = []
      -- 2. Constrain data/newtype fields and class definitions
      constrainDecl st d =
        case d of
          DData dloc dctx nm vs cs _ ->
            let pks = splitParamKs (length vs) (lookupTyConKind noLoc kmap0 nm)
                venv = zip vs pks
                dpreds = contextPredsRaw te dctx
                _ = if any isRowPred dpreds then dieLoc dloc "row constraints are not allowed on data declarations" else ()
                stD = foldl (\sa p -> checkPredKind dloc kmap0 cks0 venv p sa) st dpreds
                checkField s (cloc, pt) =
                  let (qvs, qctx, innerPt) = splitForallPType pt
                      (qks, s0) = freshKMetas (length qvs) s
                      fvenv = zip qvs qks ++ venv
                      (kf, s1) = inferTyKind cloc kmap0 fvenv (expandTy cloc te (ptypeToTy innerPt)) s0
                      s2 = unifyKindAt cloc kf KStar s1
                      qpreds = contextPredsRaw te qctx
                      _ = if any isRowPred qpreds then dieLoc cloc "row constraints are not allowed on data constructors" else ()
                  in foldl (\sa p -> checkPredKind cloc kmap0 cks0 fvenv p sa) s2 qpreds
                fields = concatMap (\(ConDecl cl _ fs _ _) -> map (\(_, pt) -> (cl, pt)) fs) cs
            in foldl checkField stD fields
          DNewtype dloc dctx nm vs (ConDecl cl _ fs _ _) _ ->
            let pks = splitParamKs (length vs) (lookupTyConKind noLoc kmap0 nm)
                venv = zip vs pks
                dpreds = contextPredsRaw te dctx
                _ = if any isRowPred dpreds then dieLoc dloc "row constraints are not allowed on newtype declarations" else ()
                stD = foldl (\sa p -> checkPredKind dloc kmap0 cks0 venv p sa) st dpreds
                checkField s (_, pt) =
                  let (qvs, qctx, innerPt) = splitForallPType pt
                      (qks, s0) = freshKMetas (length qvs) s
                      fvenv = zip qvs qks ++ venv
                      (kf, s1) = inferTyKind cl kmap0 fvenv (expandTy cl te (ptypeToTy innerPt)) s0
                      s2 = unifyKindAt cl kf KStar s1
                      qpreds = contextPredsRaw te qctx
                      _ = if any isRowPred qpreds then dieLoc cl "row constraints are not allowed on newtype constructors" else ()
                  in foldl (\sa p -> checkPredKind cl kmap0 cks0 fvenv p sa) s2 qpreds
            in foldl checkField stD fs
          DClass loc ctx cls params _ members ->
            let pks = case smLookup cls cks0 of { Just ks -> ks; Nothing -> [] }
                venv = zip params pks
                supPreds = contextPreds te params ctx
                _ = if any isRowPred supPreds then dieLoc loc "row constraints are not allowed on class declarations" else ()
                st1 = foldl (\s p -> checkPredKind loc kmap0 cks0 venv p s) st supPreds
                checkMeth s (DSig ml _ mctx mpt) =
                  let (_, fctx, mbody) = splitForallPType mpt
                      mty = expandTy ml te (ptypeToTy mbody)
                      mpreds = contextPredsRaw te (mctx ++ fctx)
                      allVs = nubStr (freeTyVarsTy mty ++ concatMap freeTyVarsPred mpreds)
                      extraVs = filter (\v -> not (elemStr v params)) allVs
                      (eks, s1) = freshKMetas (length extraVs) s
                      mvenv = venv ++ zip extraVs eks
                      (km, s2) = inferTyKind ml kmap0 mvenv mty s1
                      s3 = unifyKindAt ml km KStar s2
                  in foldl (\sa p -> checkPredKind ml kmap0 cks0 mvenv p sa) s3 mpreds
                checkMeth s _ = s
            in foldl checkMeth st1 members
          _ -> st
      KindState sub1 next1 = foldl constrainDecl st0 ds
      -- 3. Zonk inferred kinds (defaulting unconstrained kind metas to *)
      kmapZ = smFromList (map (\(k, kd) -> (k, zonkKind sub1 kd)) (smToList kmap0))
      cksZ  = smFromList (map (\(c, ks) -> (c, map (zonkKind sub1) ks)) (smToList cks0))
      -- 4. Validate signatures, annotations and instance heads. In particular
      -- a quantified row variable cannot also have kind * in the same scope.
      validateType s loc isValue ctx pty =
        let (_, fctx, body) = splitForallPType pty
            ty = expandTy loc te (ptypeToTy body)
            preds = contextPredsRaw te (ctx ++ fctx)
            vs = nubStr (freeTyVarsTy ty ++ concatMap freeTyVarsPred preds)
            (vks, s1) = freshKMetas (length vs) s
            venv = zip vs vks
            (kt, s2) = inferTyKind loc kmapZ venv ty s1
            s3 = if isValue then unifyKindAt loc kt KStar s2 else s2
        in foldl (\s4 p -> checkPredKind loc kmapZ cksZ venv p s4) s3 preds
      -- A nominal type parameter survives erasure unless it represents
      -- an ordinary value type. Store the complete action as a field or
      -- instantiate a value parameter with Effect e a instead.
      rowKind KRow = True
      rowKind (KArr a b) = rowKind a || rowKind b
      rowKind _ = False
      nominal st loc nm = if rowKind (lookupTyConKind loc kmapZ nm)
                          then dieLoc loc "row parameters on data or newtype are not supported"
                          else st
      validateDecl st d =
        case d of
          DData loc _ nm _ _ _ -> nominal st loc nm
          DNewtype loc _ nm _ _ _ -> nominal st loc nm
          DClass loc _ cls _ _ _ ->
            case smLookup cls cksZ of
              Just ks | any rowKind ks -> dieLoc loc "row parameters on classes are not supported"
              _ -> st
          DSig loc _ ctx pty -> validateType st loc True ctx pty
          DType loc _ _ pty -> validateType st loc False [] pty
          DForeignImport loc _ _ _ pty -> validateType st loc True [] pty
          DForeignExport loc _ _ _ pty -> validateType st loc True [] pty
          DInstance loc ctx q pts _ ->
            let cls = showQName q
                hdTys = map (\pt -> expandTy loc te (ptypeToTy pt)) pts
                preds = contextPredsRaw te ctx
                -- Distinct rows must never select different dictionaries
                -- after erasure. Inspect expanded types, including aliases.
                usesEffect t = elemStr "$Effect" (collectTConNames t)
                _ = if any isRowPred preds
                    then dieLoc loc "row constraints are not allowed on instances"
                    else if any usesEffect hdTys || any (\(IsIn _ ts) -> any usesEffect ts) preds
                    then dieLoc loc "Effect cannot determine an instance"
                    else ()
                vs = nubStr (concatMap freeTyVarsTy hdTys ++ concatMap freeTyVarsPred preds)
                (vks, st1) = freshKMetas (length vs) st
                venv = zip vs vks
                st2 = checkPredKind loc kmapZ cksZ venv (IsIn cls hdTys) st1
            in foldl (\s p -> checkPredKind loc kmapZ cksZ venv p s) st2 preds
          _ -> st
      _ = foldl validateDecl (KindState imEmpty next1) ds
      locals = localTypeAnnotations ds
      _ = foldl validateDecl (KindState imEmpty next1) locals
  in (kmapZ, cksZ)

-- =========================================================================
-- Instance Collection, Superclass Closure & Context Reduction
-- =========================================================================

headsOverlap :: [Ty] -> [Ty] -> Bool
headsOverlap as bs =
  if length as /= length bs then False
  else
    let av = nubStr (concatMap freeTyVarsTy as)
        bv = nubStr (concatMap freeTyVarsTy bs)
        fresh start vs = map (\(i, v) -> (v, TMeta (start + i))) (zipIdx vs)
        as' = map (substTy (fresh 0 av)) as
        bs' = map (substTy (fresh (length av) bv)) bs
        go [] [] _ = True
        go (x:xs) (y:ys) st =
          case unify x y st of
            Right st1 -> go xs ys st1
            Left _    -> False
        go _ _ _ = False
    in go as' bs' emptySubst

collectInstance :: TypeEnv -> StrMap ClassInfo -> StrMap [InstanceInfo] -> Decl -> StrMap [InstanceInfo]
collectInstance te classes instances (DInstance loc ps q pts members) =
  let cls = showQName q
      ClassInfo _ params _ _ sigs defaults = getClass loc cls classes
      headTys = map (\pt -> expandTy loc te (ptypeToTy pt)) pts
      hdVars = nubStr (concatMap freeTyVarsTy headTys)
      ctx = contextPredsRaw te ps
      defs = methodEquations sigs members
      required nm = not (smMember nm defs || smMember nm defaults)
      prev = case smLookup cls instances of { Just is -> is; Nothing -> [] }
      overlap (InstanceInfo _ other _ _) = headsOverlap headTys other
  in if length headTys /= length params
     then dieLoc loc (strConcat ["wrong number of type arguments in instance head for ", cls])
     else if all tyHeadIsVar headTys
     then dieLoc loc "instance head must have at least one type constructor"
     else if any overlap prev
     then dieLoc loc (strAppend "overlapping instances for " (showPred (IsIn cls headTys)))
     else case filter required (smKeys sigs) of
            nm : _ -> dieLoc loc (strAppend "missing method in instance: " nm)
            [] ->
              let _ = hdVars
              in smInsert cls (InstanceInfo loc headTys ctx defs : prev) instances
collectInstance _ _ instances _ = instances

nubPreds :: [Pred] -> [Pred]
nubPreds = go []
  where
    go acc [] = reverse acc
    go acc (p:ps) =
      if any (predEq p) acc then go acc ps
      else go (p : acc) ps

-- Close each superclass list once, including in diamond & multi-parameter hierarchies.
closeClass :: StrMap ClassInfo -> [Str] -> StrMap ClassInfo -> Str -> StrMap ClassInfo
closeClass raw path done cls =
  if smMember cls done then done
  else
    let ClassInfo loc params fds parents sigs defs = getClass noLoc cls raw
    in if elemStr cls path then dieLoc loc (strAppend "cyclic superclass: " cls)
       else
         let parentNames = nubStr (map (\(IsIn p _) -> p) parents)
             done1 = foldl (closeClass raw (cls : path)) done parentNames
             expandParent p@(IsIn sCls sTys) =
               if strEq sCls "~" then [p]
               else case getClass loc sCls done1 of
                 ClassInfo _ sParams _ sSupers _ _ ->
                   let sub = zip sParams sTys
                   in p : map (substPred sub) sSupers
             supers = nubPreds (concatMap expandParent parents)
         in smInsert cls (ClassInfo loc params fds supers sigs defs) done1

determinedVars :: StrMap ClassInfo -> [Pred] -> [Str] -> [Str]
determinedVars classes preds seed0 =
  let step known =
        let addPred acc (IsIn cls tys) =
              if strEq cls "~" then
                case tys of
                  [t1, t2] ->
                    let v1 = freeTyVarsTy t1
                        v2 = freeTyVarsTy t2
                        acc1 = if all (\v -> elemStr v acc) v1 then nubStr (acc ++ v2) else acc
                    in if all (\v -> elemStr v acc1) v2 then nubStr (acc1 ++ v1) else acc1
                  _ -> acc
              else case smLookup cls classes of
                Nothing -> acc
                Just (ClassInfo _ _ fds _ _ _) ->
                  let applyFd a (ls, rs) =
                        let lvs = nubStr (concatMap (\i -> if i < length tys then freeTyVarsTy (nth tys i) else []) ls)
                            rvs = nubStr (concatMap (\i -> if i < length tys then freeTyVarsTy (nth tys i) else []) rs)
                        in if all (\v -> elemStr v a) lvs then nubStr (a ++ rvs) else a
                  in foldl applyFd acc fds
        in foldl addPred known preds
      go k =
        let k1 = step k
        in if length k1 == length k then k else go k1
  in go (nubStr seed0)

checkSigAmbiguity :: TypeEnv -> StrMap ClassInfo -> Decl -> ()
checkSigAmbiguity te classes (DSig loc _ ctx pty) =
  let (_, fctx, body) = splitForallPType pty
      ty = expandTy loc te (ptypeToTy body)
      preds = contextPredsRaw te (ctx ++ fctx)
      det = determinedVars classes preds (freeTyVarsTy ty)
      checkP (IsIn _ tys) =
        let fvs = nubStr (concatMap freeTyVarsTy tys)
            checkV v = if elemStr v det then () else dieLoc loc (strAppend "ambiguous constraint variable: " v)
        in map checkV fvs
      _ = map checkP preds
  in ()
checkSigAmbiguity _ _ _ = ()

buildClassEnv :: TypeEnv -> StrMap DataInfo -> [Decl] -> [DerivedInstance] -> ClassEnv
buildClassEnv te _ ds derived =
  let raw = foldl (collectClass te) smEmpty ds
      classes = foldl (closeClass raw []) smEmpty (smKeys raw)
      allDecls = ds ++ map fst derived
      _ = checkKinds te allDecls
      _ = map (checkSigAmbiguity te classes) ds
      -- Check local signatures with contexts without re-allocating every
      -- expression/pattern annotation across large programs.
      checkLocalSig _ (DSig loc nms ctx pty) | not (null ctx) =
        checkSigAmbiguity te classes (DSig loc nms ctx pty)
      checkLocalSig _ (DClass _ _ _ _ _ ms) = foldl checkLocalSig () ms
      checkLocalSig _ (DInstance _ _ _ _ ms) = foldl checkLocalSig () ms
      checkLocalSig _ (DEqn _ _ _ (Rhs _ rs wh)) =
        foldl (\_ (GuardedRhs _ gs e) -> let _ = foldl checkLocalStmt () gs in checkLocalExpr () e) (foldl checkLocalSig () wh) rs
      checkLocalSig _ (DPatBind _ _ (Rhs _ rs wh)) =
        foldl (\_ (GuardedRhs _ gs e) -> let _ = foldl checkLocalStmt () gs in checkLocalExpr () e) (foldl checkLocalSig () wh) rs
      checkLocalSig _ _ = ()
      checkLocalStmt _ (SBind _ _ e) = checkLocalExpr () e
      checkLocalStmt _ (SLet _ bs) = foldl checkLocalSig () bs
      checkLocalStmt _ (SExpr _ e) = checkLocalExpr () e
      checkLocalExpr _ (ELet _ bs b) = checkLocalExpr (foldl checkLocalSig () bs) b
      checkLocalExpr _ (EApp _ f a) = checkLocalExpr (checkLocalExpr () f) a
      checkLocalExpr _ (ELam _ _ b) = checkLocalExpr () b
      checkLocalExpr _ (EIf _ c a b) = checkLocalExpr (checkLocalExpr (checkLocalExpr () c) a) b
      checkLocalExpr _ (EMultiIf _ rs) = foldl (\_ (GuardedRhs _ gs e) -> let _ = foldl checkLocalStmt () gs in checkLocalExpr () e) () rs
      checkLocalExpr _ (ECase _ sc as) =
        foldl (\_ (Alt _ _ rs wh) -> foldl (\_ (GuardedRhs _ gs e) -> let _ = foldl checkLocalStmt () gs in checkLocalExpr () e) (foldl checkLocalSig () wh) rs) (checkLocalExpr () sc) as
      checkLocalExpr _ (EDo _ ss) = foldl checkLocalStmt () ss
      checkLocalExpr _ (EParen _ e) = checkLocalExpr () e
      checkLocalExpr _ (ESig _ e _) = checkLocalExpr () e
      checkLocalExpr _ (ETuple _ es) = foldl checkLocalExpr () es
      checkLocalExpr _ (EList _ es) = foldl checkLocalExpr () es
      checkLocalExpr _ _ = ()
      _ = foldl checkLocalSig () ds
      addOwners m (cls, ClassInfo loc _ _ _ sigs _) =
        foldl (\acc nm -> if smMember nm acc then dieLoc loc (strAppend "duplicate method: " nm)
                          else smInsert nm cls acc) m (smKeys sigs)
      owners = foldl addOwners smEmpty (smToList classes)
      instances = foldl (collectInstance te classes) smEmpty allDecls
      fieldEntry (DInstance l _ q pts _, fields) =
        (instanceName (showQName q) (map (\pt -> expandTy l te (ptypeToTy pt)) pts), fields)
      fieldEntry _ = die "internal error: invalid derived instance"
      env@(ClassEnv _ solved _) = inferDerivedContexts (smFromList (map fieldEntry derived)) (ClassEnv classes instances owners)
      missingSupers (cls, is) =
        let ClassInfo _ params _ supers _ _ = getClass noLoc cls classes
            missing (InstanceInfo loc tys ctx _) =
              let sub = zip params tys
              in map (\p -> (loc, p)) (concatMap (\s -> reducePred env loc ctx (substPred sub s)) supers)
        in concatMap missing is
  in case concatMap missingSupers (smToList solved) of
       [] -> env
       (loc, p) : _ -> dieLoc loc (strAppend "missing superclass constraint: " (showPred p))

-- Start derived instances with empty contexts. Each round propagates field
-- requirements through manual and derived heads, including mutual recursion.
inferDerivedContexts :: StrMap [Ty] -> ClassEnv -> ClassEnv
inferDerivedContexts fields env@(ClassEnv classes instances owners) =
  let add acc p = if any (\q -> impliesPred env q p) acc then acc
                  else p : filter (\q -> not (impliesPred env p q)) acc
      refine cls i@(InstanceInfo loc hd ctx defs) =
        case smLookup (instanceName cls hd) fields of
          Nothing -> (False, i)
          Just fs ->
            let ClassInfo _ params _ supers _ _ = getClass loc cls classes
                sub = zip params hd
                needs = map (\f -> IsIn cls [f]) fs ++ map (substPred sub) supers
                wanted = concatMap (reducePred env loc ctx) needs
            in (not (null wanted), InstanceInfo loc hd (foldl add ctx wanted) defs)
      group (cls, is) =
        let rows = map (refine cls) is
        in (any fst rows, (cls, map snd rows))
      groups = map group (smToList instances)
  in if any fst groups then inferDerivedContexts fields (ClassEnv classes (smFromList (map snd groups)) owners)
     else env

-- One-way matching. Only variables belonging to the instance can bind.
matchHead :: Ty -> Ty -> [(Str, Ty)] -> Maybe [(Str, Ty)]
matchHead (TVar v) ty sub =
  case lookupStr v sub of
    Nothing -> Just ((v, ty) : sub)
    Just t  -> if tyEq t ty then Just sub else Nothing
matchHead (TCon c ps) (TCon d ts) sub =
  if strEq c d then matchHeads ps ts sub else Nothing
matchHead (TFun p q) (TFun a b) sub = matchHeads [p, q] [a, b] sub
matchHead (TApp p q) ty sub =
  case splitTApp ty of
    Just (a, b) -> matchHeads [p, q] [a, b] sub
    Nothing     -> Nothing
matchHead _ _ _ = Nothing

matchHeads :: [Ty] -> [Ty] -> [(Str, Ty)] -> Maybe [(Str, Ty)]
matchHeads [] [] sub = Just sub
matchHeads (p:ps) (t:ts) sub =
  case matchHead p t sub of
    Just sub1 -> matchHeads ps ts sub1
    Nothing   -> Nothing
matchHeads _ _ _ = Nothing

findInstanceMaybe :: ClassEnv -> Pred -> Maybe (InstanceInfo, [(Str, Ty)])
findInstanceMaybe (ClassEnv _ instances _) (IsIn cls tys) =
  let search [] = Nothing
      search (i@(InstanceInfo _ hd _ _) : rest) =
        case matchHeads hd tys [] of
          Just sub -> Just (i, sub)
          Nothing  -> search rest
  in case smLookup cls instances of { Just is -> search is; Nothing -> Nothing }

findInstance :: ClassEnv -> SLoc -> Pred -> (InstanceInfo, [(Str, Ty)])
findInstance env loc pred =
  case findInstanceMaybe env pred of
    Just res -> res
    Nothing  -> dieLoc loc (strAppend "no instance for " (showPred pred))

impliesPred :: ClassEnv -> Pred -> Pred -> Bool
impliesPred (ClassEnv classes _ _) g@(IsIn given gTys) wanted@(IsIn wCls wTys) =
  if strEq wCls "~" then
    case wTys of
      [a, b] -> tyEq a b || predEq g wanted
      _      -> predEq g wanted
  else if predEq g wanted then True
  else if strEq given "~" then False
  else
    case getClass noLoc given classes of
      ClassInfo _ params _ supers _ _ ->
        let sub = zip params gTys
        in any (\sp -> predEq (substPred sub sp) wanted) supers

-- Non-failing check whether a ground predicate is satisfied by instances in ClassEnv.
hasGroundInstance :: ClassEnv -> Pred -> Bool
hasGroundInstance env = go 0
  where
    go depth p@(IsIn cls tys) =
      if depth > 40 then False
      else if strEq cls "~" then
        case tys of
          [a, b] -> tyEq a b
          _      -> False
      else
        case findInstanceMaybe env p of
          Just (InstanceInfo _ _ ctx _, sub) ->
            all (\q -> go (depth + 1) (substPred sub q)) ctx
          Nothing -> False

-- Non-panicking predicate satisfaction check (used by fhsi interactive evaluation).
hasInstance :: ClassEnv -> Pred -> Bool
hasInstance env = go 0
  where
    go depth p@(IsIn cls tys) =
      if depth > 40 then False
      else if strEq cls "~" then
        case tys of { [a, b] -> tyEq a b; _ -> False }
      else
        case findInstanceMaybe env p of
          Just (InstanceInfo _ _ ctx _, sub) ->
            all (\q -> go (depth + 1) (substPred sub q)) ctx
          Nothing -> False

-- Reduce structured predicates using instances and keep variable-headed predicates
-- for generalization. Bounded depth guards flexible instances against loops.
reducePred :: ClassEnv -> SLoc -> [Pred] -> Pred -> [Pred]
reducePred env loc givens = go 0
  where
    go depth p@(IsIn cls tys) =
      if depth > 50 then dieLoc loc (strAppend "context reduction stack overflow for " (showPred p))
      else if strEq cls "~" then
        case tys of
          [a, b] ->
            if tyEq a b || any (\g -> impliesPred env g p) givens then []
            else if null (freeTyVarsTy a) && null (freeTyVarsTy b) && null (freeMetasTy a) && null (freeMetasTy b)
            then dieLoc loc (strConcat ["type equality failed: ", showTy a, " ~ ", showTy b])
            else [p]
          _ -> dieLoc loc "invalid type equality predicate"
      else if any (\g -> impliesPred env g p) givens then []
      else if all tyHeadIsVar tys then [p]
      else
        case findInstanceMaybe env p of
          Just (InstanceInfo _ _ ctx _, sub) ->
            concatMap (\q -> go (depth + 1) (substPred sub q)) ctx
          Nothing ->
            if any tyHeadIsVar tys then [p]
            else dieLoc loc (strAppend "no instance for " (showPred p))

-- Improve meta variables via equality predicates (~) and functional dependencies.
improveWanted :: ClassEnv -> [Pred] -> Subst -> [(SLoc, Pred)] -> Subst
-- With no predicates the fold is the identity. Skip both full
-- substitution-size traversals, including for nested local bindings.
improveWanted _ _ sub0 [] = sub0
improveWanted (ClassEnv classes instances _) givens sub0 wanted =
  let unifyOrDie loc t1 t2 s =
        case unify t1 t2 s of
          Right s1 -> s1
          Left msg -> dieLoc loc (strAppend "type inference failed: " msg)
      unifyLists _ [] [] s = s
      unifyLists loc (a:as) (b:bs) s = unifyLists loc as bs (unifyOrDie loc a b s)
      unifyLists _ _ _ s = s
      improveOne s (loc, IsIn cls tys0) =
        let tys = map (applySubst s) tys0
        in if strEq cls "~" then
             case tys of
               [a, b] -> unifyOrDie loc a b s
               _      -> s
           else case smLookup cls classes of
             Nothing -> s
             Just (ClassInfo _ _ fds _ _ _) ->
               let instList = case smLookup cls instances of { Just is -> is; Nothing -> [] }
                   stepInstEq stA (InstanceInfo _ hd ictx _) =
                     let eqPs = filter (\(IsIn c _) -> strEq c "~") ictx
                     in if null eqPs then stA
                        else case matchHeads hd (map (applySubst stA) tys) [] of
                               Nothing -> stA
                               Just msub ->
                                 foldl (\stB (IsIn _ etys) ->
                                   case etys of
                                     [e1, e2] -> unifyOrDie loc (substTy msub e1) (substTy msub e2) stB
                                     _        -> stB) stA eqPs
                   sEq = foldl stepInstEq s instList
               in if null fds then sEq
                  else
                    let matchingGivens = filter (\(IsIn gc _) -> strEq gc cls) givens
                        applyFd st (ls, rs) =
                          let wLhs = map (\i -> applySubst st (nth tys i)) ls
                              wRhs = map (\i -> applySubst st (nth tys i)) rs
                              stepGiven stA (IsIn _ gtys) =
                                let gLhs = map (\i -> nth gtys i) ls
                                    gRhs = map (\i -> nth gtys i) rs
                                in if tyListEq wLhs gLhs then unifyLists loc wRhs gRhs stA else stA
                              st1 = foldl stepGiven st matchingGivens
                              wLhs1 = map (\i -> applySubst st1 (nth tys i)) ls
                              wRhs1 = map (\i -> applySubst st1 (nth tys i)) rs
                              stepInst stA (InstanceInfo _ hd _ _) =
                                let iLhs = map (\i -> nth hd i) ls
                                    iRhs = map (\i -> nth hd i) rs
                                in case matchHeads iLhs wLhs1 [] of
                                     Nothing -> stA
                                     Just msub ->
                                       let rhsVs = nubStr (concatMap freeTyVarsTy iRhs)
                                       in if all (\v -> case lookupStr v msub of { Just _ -> True; Nothing -> False }) rhsVs
                                          then unifyLists loc wRhs1 (map (substTy msub) iRhs) stA
                                          else stA
                          in foldl stepInst st1 instList
                    in foldl applyFd sEq fds
      loop k s =
        if k > 30 then s
        else
          let s1 = foldl improveOne s wanted
          in if imSize s1 == imSize s then s1 else loop (k + 1) s1
  in loop 0 sub0

defaultName :: Str -> Str
defaultName nm = strAppend nm "$default"

instanceName :: Str -> [Ty] -> Str
instanceName nm hd = strConcat [nm, "$inst$", strJoin "_" (map showTy hd)]

extractEqSubst :: [Pred] -> [(Str, Ty)]
extractEqSubst ps =
  let step acc (IsIn cls [a, b]) | strEq cls "~" =
        case (a, b) of
          (TVar v, t) -> (v, t) : acc
          (t, TVar v) -> (v, t) : acc
          _           -> acc
      step acc _ = acc
  in foldl step [] ps

-- Instance variables and method-only variables have independent scopes.
instanceScheme :: Int -> [Ty] -> [Pred] -> Scheme -> Scheme
instanceScheme k hd ctx (Scheme allVs (_:ps) ty) =
  let (cParams, vs) = splitAt k allVs
      extra = map (strAppend "$method$") vs
      sub = zip cParams hd ++ zip vs (map TVar extra)
      hdVars = nubStr (concatMap freeTyVarsTy hd)
      eqSub = extractEqSubst ctx
      ty1 = substTy eqSub (substTy sub ty)
      ps1 = map (substPred eqSub) (ctx ++ map (substPred sub) ps)
  in Scheme (hdVars ++ extra) ps1 ty1
instanceScheme _ _ _ _ = die "internal error: invalid method scheme"

-- Public methods only contribute signatures. Implementations and defaults
-- enter ordinary SCC inference under private names and have no entry roots.
classBindings :: ClassEnv -> [(Str, Scheme, [Decl])]
classBindings (ClassEnv classes instances _) =
  let methods (ClassInfo _ _ _ _ sigs defaults) =
        let binding (nm, sig) = (nm, sig, []) :
              (case smLookup nm defaults of { Just ds -> [(defaultName nm, sig, ds)]; Nothing -> [] })
        in concatMap binding (smToList sigs)
      implementations (cls, is) =
        let ClassInfo _ params _ _ sigs _ = getClass noLoc cls classes
            k = length params
            impl (InstanceInfo loc hd ctx defs) =
              let binding (nm, ds) =
                    case smLookup nm sigs of
                      Just sig -> (instanceName nm hd, instanceScheme k hd ctx sig, ds)
                      Nothing  -> dieLoc loc (strAppend "unknown method: " nm)
              in map binding (smToList defs)
        in concatMap impl is
  in concatMap methods (smVals classes) ++ concatMap implementations (smToList instances)

resolveMethod :: ClassEnv -> SLoc -> Str -> [Ty] -> (Str, [Ty])
resolveMethod env@(ClassEnv classes _ owners) loc nm ts =
  case smLookup nm owners of
    Nothing -> (nm, ts)
    Just cls ->
      let ClassInfo _ params _ _ _ _ = getClass loc cls classes
          k = length params
      in if length ts < k then dieLoc loc (strAppend "missing class type argument for " nm)
         else
           let (hdArgs, rest) = splitAt k ts
               (InstanceInfo _ hd _ defs, sub) = findInstance env loc (IsIn cls hdArgs)
               hdVars = nubStr (concatMap freeTyVarsTy hd)
           in if smMember nm defs
              then (instanceName nm hd, map (\v -> substTy sub (TVar v)) hdVars ++ rest)
              else (defaultName nm, ts)
