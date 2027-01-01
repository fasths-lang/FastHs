module Fhs.Infer where
import Fhs.Util
import Fhs.StrMap
import Fhs.IntMap
import Fhs.Syntax
import Fhs.Types
import Fhs.Classes
import Fhs.Desugar
import Fhs.Dependencies
import Fhs.Effects

-- =========================================================================
-- Core Program & Top-Level SCC Hindley-Milner Inference
-- =========================================================================

-- The last field is compile-time metadata for REPL and MIR auditing.
data CoreProg = CoreProg Tables (StrMap (Scheme, Exp)) Int EffectSigs

isTrustedLibrary :: Str -> Str -> SLoc -> Bool
isTrustedLibrary = installedSource

cpEffectSig :: CoreProg -> Str -> Maybe Scheme
cpEffectSig (CoreProg tbl _ _ sigs) g =
  case smLookup g sigs of
    Just sc -> Just sc
    Nothing -> lookupSig tbl g

cpSurface :: CoreProg -> Tables
cpSurface (CoreProg t _ _ sigs) =
  foldl (\tbl (n,s) -> insertSig n s tbl) t (smToList sigs)

cpTables :: CoreProg -> Tables
cpTables (CoreProg t _ _ _) = t

cpGlobals :: CoreProg -> StrMap (Scheme, Exp)
cpGlobals (CoreProg _ g _ _) = g

cpNextId :: CoreProg -> Int
cpNextId (CoreProg _ _ i _) = i

lookupGlobalCore :: CoreProg -> Str -> Maybe (Scheme, Exp)
lookupGlobalCore (CoreProg _ gs _ _) g = smLookup g gs

getGlobalCore :: CoreProg -> Str -> (Scheme, Exp)
getGlobalCore (CoreProg _ gs _ _) g =
  case smLookup g gs of
    Just res -> res
    Nothing  -> die (strAppend "missing definition for global: " g)

-- =========================================================================
-- Inference State & Unification
-- =========================================================================

-- Wanted predicates retain the call site for instance diagnostics.
data InferState = InferState Subst Int [(SLoc, Pred)]

isSubst :: InferState -> Subst
isSubst (InferState s _ _) = s

freshInferMeta :: InferState -> (Ty, InferState)
freshInferMeta (InferState s m ws) = (TMeta m, InferState s (m + 1) ws)

unifyAt :: SLoc -> Ty -> Ty -> InferState -> InferState
unifyAt loc t1 t2 (InferState s m ws) =
  case unify t1 t2 s of
    Right s' -> InferState s' m ws
    Left msg ->
      dieLoc loc (strAppend "type inference failed: " msg)

data LocalScheme
  = LMono Ty
  | LPoly [Str] [Pred] Ty

type TyEnv = [(Str, LocalScheme)]

freshInferMetas :: Int -> InferState -> ([Ty], InferState)
freshInferMetas k0 st0 =
  let go k st acc =
        if k <= 0 then (reverse acc, st)
        else let (m, st1) = freshInferMeta st
             in go (k - 1) st1 (m : acc)
  in go k0 st0 []

freeMetasLocalEnv :: Subst -> TyEnv -> [Int]
freeMetasLocalEnv sub env =
  let goOne (_, LMono ty)       = freeMetasTy (applySubst sub ty)
      goOne (_, LPoly _ ctx ty) =
        freeMetasTy (applySubst sub ty) ++
        concatMap (\(IsIn _ ts) -> concatMap (\t -> freeMetasTy (applySubst sub t)) ts) ctx
  in nubInt (concatMap goOne env)

substMetaExp :: Subst -> IntMap Ty -> Exp -> Exp
substMetaExp sub genMap e0 =
  let st t =
        let t1 = applySubst sub t
        in if imNull genMap then t1 else substMetaTy genMap t1
      go (Exp ty loc nd) = Exp (st ty) loc (goN nd)
      goN nd =
        case nd of
          CVar x -> CVar x
          CLocalInst x ts -> CLocalInst x (map st ts)
          CGlobal g ts -> CGlobal g (map st ts)
          CCon c ts -> CCon c (map st ts)
          CLit n -> CLit n
          CChar n -> CChar n
          CStr s -> CStr s
          CApp f as -> CApp (go f) (map go as)
          CLam l u ps b -> CLam l u (map (\(p, t) -> (p, st t)) ps) (go b)
          CLet x r b -> CLet x (go r) (go b)
          CLetPoly u x tvs r b -> CLetPoly u x tvs (go r) (go b)
          CLetRec u bs b -> CLetRec u (map (\(f, e) -> (f, go e)) bs) (go b)
          CLetRecPoly u bs b -> CLetRecPoly u (map (\(f, tvs, e) -> (f, tvs, go e)) bs) (go b)
          CIf c t e -> CIf (go c) (go t) (go e)
          CCase sc x alts md ->
            CCase (go sc) x
              (map (\(c, fs, b) -> (c, map (\(f, ft) -> (f, st ft)) fs, go b)) alts)
              (case md of { Nothing -> Nothing; Just d -> Just (go d) })
          CTrap m -> CTrap m
          CAnn t e -> CAnn (st t) (go e)
          CAnnPoly tvs ctx t e ->
            CAnnPoly tvs (map (\(IsIn c ts) -> IsIn c (map st ts)) ctx) (st t) (go e)
  in go e0

-- Preserve local class assumptions in the row-checking view of Core.
-- Specialization still receives the same unannotated tree.
keepLocalContext :: [Str] -> [Pred] -> Exp -> Exp
keepLocalContext _ [] e = e
keepLocalContext vs ctx e = Exp (eTy e) (eLoc e) (CAnnPoly vs ctx (eTy e) e)

checkLocalPreds :: ClassEnv -> SLoc -> [Pred] -> [Str] -> Subst -> [(SLoc, Pred)] -> [(SLoc, Pred)]
checkLocalPreds cenv sloc givens rigidTvs sub ws =
  let step acc (ploc, IsIn cls tys) =
        let p = IsIn cls (map (applySubst sub) tys)
            red = reducePred cenv ploc givens p
            checkOne a q =
              if any (\v -> elemStr v rigidTvs) (freeTyVarsPred q)
              then dieLoc sloc (strAppend "missing constraint: " (showPred q))
              else (ploc, q) : a
        in foldl checkOne acc red
  in reverse (foldl step [] ws)

inferExp :: Tables -> [Pred] -> TyEnv -> Exp -> InferState -> (Exp, InferState)
inferExp tbl givens env e0@(Exp ty loc node) st =
  case node of
    CVar x ->
      case lookupStr x env of
        Just (LMono tx) -> (e0, unifyAt loc ty tx st)
        Just (LPoly tvs ctx pty) ->
          let (ms, st1) = freshInferMetas (length tvs) st
              sub = zip tvs ms
              InferState s m ws = unifyAt loc ty (substTy sub pty) st1
              ws1 = foldl (\acc p -> (loc, substPred sub p) : acc) ws ctx
          in (Exp ty loc (CLocalInst x ms), InferState s m ws1)
        Nothing -> dieLoc loc (strAppend "internal error: unbound local var during inference: " x)
    CLocalInst _ _ -> (e0, st)
    CGlobal g ts ->
      case lookupSig tbl g of
        Just (Scheme tvs ctx gty) ->
          let sub = zip tvs (map eraseEffects ts)
              InferState s m ws = unifyAt loc ty (substTy sub gty) st
          in (e0, InferState s m (foldl (\acc p -> (loc, substPred sub p) : acc) ws ctx))
        Nothing -> dieLoc loc (strAppend "internal error: missing signature for global: " g)
    CCon c ts ->
      case lookupConInfo tbl c of
        Just ci ->
          let InferState s m ws = unifyAt loc ty (eraseEffects (constructorType (tblTypeEnv tbl) ci ts)) st
              sub = zip (ciTyVars ci) (map eraseEffects ts)
          in (e0, InferState s m (foldl (\acc p -> (loc, substPred sub p) : acc) ws (ciCtx ci)))
        Nothing -> dieLoc loc (strAppend "internal error: unknown constructor: " c)
    CLit _ ->
      (e0, unifyAt loc ty tyInt st)
    CChar _ ->
      (e0, unifyAt loc ty tyChar st)
    CStr _ ->
      (e0, unifyAt loc ty tyStr st)
    CAnn annTy e ->
      let (e1, st1) = inferExp tbl givens env e st
          st2 = unifyAt loc (eTy e1) (eraseEffects annTy) st1
      in (Exp ty loc (CAnn annTy e1), unifyAt loc ty (eraseEffects annTy) st2)
    CAnnPoly _ _ _ e ->
      inferExp tbl givens env e st
    CApp f args ->
      let (f1, st1) = inferExp tbl givens env f st
          goArgs [] s acc = (reverse acc, s)
          goArgs (a:as) s acc =
            let (a1, s1) = inferExp tbl givens env a s
            in goArgs as s1 (a1 : acc)
          (args1, st2) = goArgs args st1 []
      in (Exp ty loc (CApp f1 args1), unifyAt loc (eTy f1) (mkTFun (map eTy args1) ty) st2)
    CLam l u params body ->
      let env' = map (\(p, t) -> (p, LMono t)) params ++ env
          (body1, st1) = inferExp tbl givens env' body st
      in (Exp ty loc (CLam l u params body1), unifyAt loc ty (mkTFun (map snd params) (eTy body1)) st1)
    CLet x rhs body ->
      case rhs of
        Exp _ sloc (CAnnPoly sigTvs sigCtx sigTy inner) ->
          let InferState s0 m0 wsOuter = st
              uid = m0
              renSub = map (\v -> (v, TVar (strConcat ["$ls", showInt uid, "_", v]))) sigTvs
              sigTvs' = map (\v -> strConcat ["$ls", showInt uid, "_", v]) sigTvs
              sigCtx' = map (substPred renSub) sigCtx
              (_, classCtx') = splitRowPreds sigCtx'
              sigTy' = substTy renSub sigTy
              (inner1, st1) = inferExp tbl (classCtx' ++ givens) env inner (InferState s0 (m0 + 1) [])
              InferState s2 m2 wsRhs = unifyAt sloc (eTy inner1) (eraseEffects sigTy') st1
              s2b = improveWanted (tblClasses tbl) (classCtx' ++ givens) s2 wsRhs
              outerExtra = checkLocalPreds (tblClasses tbl) sloc (classCtx' ++ givens) sigTvs' s2b wsRhs
              innerZ = substMetaExp s2b imEmpty (Exp (eTy inner1) sloc (CAnn sigTy' inner1))
              env' = (x, LPoly sigTvs' classCtx' (eraseEffects sigTy')) : env
              (body1, stB) = inferExp tbl givens env' body (InferState s2b m2 (outerExtra ++ wsOuter))
          in (Exp ty loc (CLetPoly uid x sigTvs' (keepLocalContext sigTvs' sigCtx' innerZ) body1), unifyAt loc ty (eTy body1) stB)
        _ ->
          let InferState s0 m0 wsOuter = st
              (rhs1, InferState s1 m1 wsRhs) = inferExp tbl givens env rhs (InferState s0 m0 [])
              s1b = improveWanted (tblClasses tbl) givens s1 wsRhs
              rhsTy = applySubst s1b (eTy rhs1)
              rhsMs = freeMetasTy rhsTy
              -- No candidates means genMs is empty regardless of badMs.
              envMs = if null rhsMs then [] else freeMetasLocalEnv s1b env
              candMs = filter (\m -> not (elemInt m envMs)) rhsMs
              -- Predicates mentioning both a candidate meta and an outer env meta block generalization of that candidate
              predMetas (_, IsIn _ ts) = nubInt (concatMap (\t -> freeMetasTy (applySubst s1b t)) ts)
              badMs = nubInt (concatMap (\wp ->
                                           let pms = predMetas wp
                                           in if any (\m -> elemInt m envMs) pms then pms else [])
                                        wsRhs)
              genMs = filter (\m -> not (elemInt m badMs)) candMs
              isLocalWp wp =
                let pms = predMetas wp
                in not (null pms) && all (\m -> elemInt m genMs) pms
              localWs = filter isLocalWp wsRhs
              outerWs = filter (\wp -> not (isLocalWp wp)) wsRhs
              -- Haskell 2010 Monomorphism Restriction (Ch. 4.5.5) for unsigned local bindings:
              -- generalize functions (lambdas) or unconstrained polymorphic values.
              canGen = not (null genMs) && (isLamExp rhs1 || null localWs)
          in if canGen then
               let uid = m1
                   genMap = foldl (\mp m -> imInsert m (TVar (strAppend "$lp" (showInt m))) mp) imEmpty genMs
                   genTvs = map (\m -> strAppend "$lp" (showInt m)) genMs
                   genTy = substMetaTy genMap rhsTy
                   addP acc (ploc, IsIn cls ts) =
                     let p = IsIn cls (map (\t -> substMetaTy genMap (applySubst s1b t)) ts)
                         red = reducePred (tblClasses tbl) ploc givens p
                     in foldl (\a q -> if any (\r -> impliesPred (tblClasses tbl) r q) a then a
                                       else q : filter (\r -> not (impliesPred (tblClasses tbl) q r)) a)
                              acc red
                   genCtx = foldl addP [] localWs
                   rhsGen = substMetaExp s1b genMap rhs1
                   env' = (x, LPoly genTvs genCtx genTy) : env
                   (body1, stB) = inferExp tbl givens env' body (InferState s1b (m1 + 1) (outerWs ++ wsOuter))
               in (Exp ty loc (CLetPoly uid x genTvs (keepLocalContext genTvs genCtx rhsGen) body1), unifyAt loc ty (eTy body1) stB)
             else
               let env' = (x, LMono (eTy rhs1)) : env
                   (body1, stB) = inferExp tbl givens env' body (InferState s1b m1 (wsRhs ++ wsOuter))
               in (Exp ty loc (CLet x rhs1 body1), unifyAt loc ty (eTy body1) stB)
    CLetRec uid binds body ->
      let hasPolySig (_, Exp _ _ (CAnnPoly _ _ _ _)) = True
          hasPolySig _ = False
      in if any hasPolySig binds then
           let InferState s0 m0 wsOuter = st
               prep [] m acc = (reverse acc, m)
               prep ((f, e) : rs) m acc =
                 case e of
                   Exp _ sloc (CAnnPoly sigTvs sigCtx sigTy inner) ->
                     let renSub = map (\v -> (v, TVar (strConcat ["$ls", showInt m, "_", v]))) sigTvs
                         sigTvs' = map (\v -> strConcat ["$ls", showInt m, "_", v]) sigTvs
                         sigCtx' = map (substPred renSub) sigCtx
                         sigTy' = substTy renSub sigTy
                     in prep rs (m + 1) ((f, Just (sloc, sigTvs', sigCtx', sigTy'), inner) : acc)
                   _ -> prep rs m ((f, Nothing, e) : acc)
               (prepped, m1) = prep binds m0 []
               mkEnvEntry (f, Just (_, tvs, ctx, sty), _) = (f, LPoly tvs (snd (splitRowPreds ctx)) (eraseEffects sty))
               mkEnvEntry (f, Nothing, e)                 = (f, LMono (eTy e))
               env' = map mkEnvEntry prepped ++ env
               checkOne (sAcc, mAcc, wsAcc, bAcc) (f, mSig, inner) =
                 case mSig of
                   Just (sloc, tvs, ctx, sty) ->
                     let (_, classCtx) = splitRowPreds ctx
                         (inner1, st1) = inferExp tbl (classCtx ++ givens) env' inner (InferState sAcc mAcc [])
                         InferState s2 m2 wsRhs = unifyAt sloc (eTy inner1) (eraseEffects sty) st1
                         s2b = improveWanted (tblClasses tbl) (classCtx ++ givens) s2 wsRhs
                         extra = checkLocalPreds (tblClasses tbl) sloc (classCtx ++ givens) tvs s2b wsRhs
                     in (s2b, m2, extra ++ wsAcc, (f, tvs, keepLocalContext tvs ctx (substMetaExp s2b imEmpty (Exp (eTy inner1) sloc (CAnn sty inner1)))) : bAcc)
                   Nothing ->
                     let (inner1, InferState s2 m2 wsRhs) = inferExp tbl givens env' inner (InferState sAcc mAcc wsAcc)
                     in (s2, m2, wsRhs, (f, [], inner1) : bAcc)
               (sF, mF, wsF, revBinds) = foldl checkOne (s0, m1, wsOuter, []) prepped
               (body1, stB) = inferExp tbl givens env' body (InferState sF mF wsF)
           in (Exp ty loc (CLetRecPoly uid (reverse revBinds) body1), unifyAt loc ty (eTy body1) stB)
         else
           let InferState s0 m0 wsOuter = st
               envMono = map (\(f, e) -> (f, LMono (eTy e))) binds ++ env
               goBs [] s acc = (reverse acc, s)
               goBs ((f, e) : rs) s acc =
                 let (e1, s1) = inferExp tbl givens envMono e s
                 in goBs rs s1 ((f, e1) : acc)
               (binds1, InferState s1 m1 wsRhs) = goBs binds (InferState s0 m0 []) []
               s1b = improveWanted (tblClasses tbl) givens s1 wsRhs
               allMs = nubInt (concatMap (\(_, e) -> freeMetasTy (applySubst s1b (eTy e))) binds1)
               envMs = if null allMs then [] else freeMetasLocalEnv s1b env
               candMs = filter (\m -> not (elemInt m envMs)) allMs
               predMetas (_, IsIn _ ts) = nubInt (concatMap (\t -> freeMetasTy (applySubst s1b t)) ts)
               badMs = nubInt (concatMap (\wp ->
                                            let pms = predMetas wp
                                            in if any (\m -> elemInt m envMs) pms then pms else [])
                                         wsRhs)
               genMs = filter (\m -> not (elemInt m badMs)) candMs
               isLocalWp wp =
                 let pms = predMetas wp
                 in not (null pms) && all (\m -> elemInt m genMs) pms
               localWs = filter isLocalWp wsRhs
               outerWs = filter (\wp -> not (isLocalWp wp)) wsRhs
           in if not (null genMs) then
                let genMap = foldl (\mp m -> imInsert m (TVar (strAppend "$lp" (showInt m))) mp) imEmpty genMs
                    genTvs = map (\m -> strAppend "$lp" (showInt m)) genMs
                    addP acc (ploc, IsIn cls ts) =
                      let p = IsIn cls (map (\t -> substMetaTy genMap (applySubst s1b t)) ts)
                          red = reducePred (tblClasses tbl) ploc givens p
                      in foldl (\a q -> if any (\r -> impliesPred (tblClasses tbl) r q) a then a
                                        else q : filter (\r -> not (impliesPred (tblClasses tbl) q r)) a)
                               acc red
                    genCtx = foldl addP [] localWs
                    polyBinds = map (\(f, e) -> (f, genTvs, substMetaExp s1b genMap e)) binds1
                    -- Note: recursive calls inside polyBinds were inferred as CVar f (monomorphic within the group);
                    -- rewrite CVar f -> CLocalInst f (map TVar genTvs) so Spec handles self-calls uniformly!
                    polyNames = map fst binds1
                    genTyArgs = map TVar genTvs
                    patchRec (Exp ety eloc nd) = Exp ety eloc (patchN nd)
                    patchN nd =
                      case nd of
                        CVar v | elemStr v polyNames -> CLocalInst v genTyArgs
                        CApp f as -> CApp (patchRec f) (map patchRec as)
                        CLam l u ps b -> CLam l u ps (patchRec b)
                        CLet x r b -> CLet x (patchRec r) (patchRec b)
                        CLetPoly u x tvs r b -> CLetPoly u x tvs (patchRec r) (patchRec b)
                        CLetRec u bs b -> CLetRec u (map (\(fn, fe) -> (fn, patchRec fe)) bs) (patchRec b)
                        CLetRecPoly u bs b -> CLetRecPoly u (map (\(fn, tvs, fe) -> (fn, tvs, patchRec fe)) bs) (patchRec b)
                        CIf c t e -> CIf (patchRec c) (patchRec t) (patchRec e)
                        CCase sc x alts md ->
                          CCase (patchRec sc) x
                            (map (\(c, fs, b) -> (c, fs, patchRec b)) alts)
                            (case md of { Nothing -> Nothing; Just d -> Just (patchRec d) })
                        CAnn t e -> CAnn t (patchRec e)
                        _ -> nd
                    polyBinds' = map (\(f, tvs, e) -> (f, tvs, keepLocalContext tvs genCtx (patchRec e))) polyBinds
                    envPoly = map (\(f, _, e) -> (f, LPoly genTvs genCtx (eTy e))) polyBinds' ++ env
                    (body1, stB) = inferExp tbl givens envPoly body (InferState s1b m1 (outerWs ++ wsOuter))
                in (Exp ty loc (CLetRecPoly uid polyBinds' body1), unifyAt loc ty (eTy body1) stB)
              else
                let (body1, stB) = inferExp tbl givens envMono body (InferState s1b m1 (wsRhs ++ wsOuter))
                in (Exp ty loc (CLetRec uid binds1 body1), unifyAt loc ty (eTy body1) stB)
    CIf c t e ->
      let (c1, st1) = inferExp tbl givens env c st
          (t1, st2) = inferExp tbl givens env t st1
          (e1, st3) = inferExp tbl givens env e st2
          st4 = unifyAt loc (eTy c1) tyBool st3
          st5 = unifyAt loc (eTy t1) ty st4
      in (Exp ty loc (CIf c1 t1 e1), unifyAt loc (eTy e1) ty st5)
    CCase scrut scrutVar alts mdef ->
      let (scrut1, st1) = inferExp tbl givens env scrut st
          envS = (scrutVar, LMono (eTy scrut1)) : env
          goAlts [] s acc = (reverse acc, s)
          goAlts (alt:rs) s acc =
            let (alt1, s1) = inferAlt tbl givens envS (eTy scrut1) ty alt s
            in goAlts rs s1 (alt1 : acc)
          (alts1, st2) = goAlts alts st1 []
      in case mdef of
           Nothing -> (Exp ty loc (CCase scrut1 scrutVar alts1 Nothing), st2)
           Just d  ->
             let (d1, st3) = inferExp tbl givens envS d st2
             in (Exp ty loc (CCase scrut1 scrutVar alts1 (Just d1)), unifyAt loc (eTy d1) ty st3)
    CTrap _ -> (e0, st)

inferAlt :: Tables -> [Pred] -> TyEnv -> Ty -> Ty -> (Str, [(Str, Ty)], Exp) -> InferState -> ((Str, [(Str, Ty)], Exp), InferState)
inferAlt tbl givens envS scrutTy resTy (conName, fbinds, body) st =
  let aloc = eLoc body
  in case lookupConInfo tbl conName of
       Nothing -> dieLoc aloc (strAppend "internal error: unknown constructor in case: " conName)
       Just ci ->
         let (ms, st1) = freshInferMetas (length (ciTyVars ci)) st
             (rkMs, st1b) = freshInferMetas (length (ciRank2Vars ci)) st1
             sub = zip (ciTyVars ci) ms ++ zip (ciRank2Vars ci) rkMs
             st2 = unifyAt aloc scrutTy (TCon (ciType ci) ms) st1b
             expFields = map (\f -> eraseEffects (substTy sub f)) (ciFields ci)
             InferState sA mA wsA = foldl (\s ((_, fty), ef) -> unifyAt aloc fty ef s) st2 (zip fbinds expFields)
             st3 = InferState sA mA (foldl (\acc p -> (aloc, substPred sub p) : acc) wsA (ciCtx ci))
             (body1, st4) = inferExp tbl givens (map (\(fn, ft) -> (fn, LMono ft)) fbinds ++ envS) body st3
         in ((conName, fbinds, body1), unifyAt aloc (eTy body1) resTy st4)

-- =========================================================================
-- Zonking & Generalization
-- =========================================================================

zonkExp :: Bool -> Subst -> IntMap Ty -> StrMap [Ty] -> Exp -> Exp
zonkExp keepRows sub genMap patchGlobals e0 =
  let zt t = zonkAndGenTy sub genMap t
      arg t = if keepRows then zt t else zt (eraseEffects t)
      go (Exp ty loc node) =
        case node of
          CAnn t inner | keepRows && hasAction t -> Exp (zt ty) loc (CAnn (zt t) (go inner))
          CAnn _ inner -> go inner
          CAnnPoly vs ctx t inner | keepRows ->
            let ps = map (\(IsIn c ts) -> IsIn c (map zt ts)) ctx
            in Exp (zt ty) loc (CAnnPoly vs ps (zt t) (go inner))
          CAnnPoly _ _ _ inner -> go inner
          CVar x       -> Exp (zt ty) loc (CVar x)
          CLocalInst x ts -> Exp (zt ty) loc (CLocalInst x (map zt ts))
          CGlobal g ts ->
            let ts' = if null ts then
                        case smLookup g patchGlobals of
                          Just pts -> pts
                          Nothing  -> []
                      else map arg ts
            in Exp (zt ty) loc (CGlobal g ts')
          CCon c ts     -> Exp (zt ty) loc (CCon c (map arg ts))
          CLit n        -> Exp (zt ty) loc (CLit n)
          CChar n       -> Exp (zt ty) loc (CChar n)
          CStr s        -> Exp (zt ty) loc (CStr s)
          CApp f as     -> Exp (zt ty) loc (CApp (go f) (map go as))
          CLam l u ps b -> Exp (zt ty) loc (CLam l u (map (\(p, t) -> (p, zt t)) ps) (go b))
          CLet x r b    -> Exp (zt ty) loc (CLet x (go r) (go b))
          CLetPoly u x tvs r b -> Exp (zt ty) loc (CLetPoly u x tvs (go r) (go b))
          CLetRec u bs b -> Exp (zt ty) loc (CLetRec u (map (\(f, e) -> (f, go e)) bs) (go b))
          CLetRecPoly u bs b -> Exp (zt ty) loc (CLetRecPoly u (map (\(f, tvs, e) -> (f, tvs, go e)) bs) (go b))
          CIf c t e     -> Exp (zt ty) loc (CIf (go c) (go t) (go e))
          CCase sc x alts md ->
            Exp (zt ty) loc
              (CCase (go sc) x
                (map (\(c, fs, b) -> (c, map (\(f, ft) -> (f, zt ft)) fs, go b)) alts)
                (case md of { Nothing -> Nothing; Just d -> Just (go d) }))
          CTrap m       -> Exp (zt ty) loc (CTrap m)
  in go e0

-- =========================================================================
-- Whole-Program SCC Inference Driver
-- =========================================================================

isNumericClass :: Str -> Bool
isNumericClass cls =
  strEq cls "FastPrelude.Num" || strEq cls "FastPrelude.Real" ||
  strEq cls "FastPrelude.Integral" || strEq cls "FastPrelude.Fractional" ||
  strEq cls "FastPrelude.RealFrac" || strEq cls "FastPrelude.Floating" ||
  strEq cls "FastPrelude.RealFloat"

isDefaultableStdClass :: Str -> Bool
isDefaultableStdClass cls =
  isNumericClass cls ||
  strEq cls "FastPrelude.Eq" || strEq cls "FastPrelude.Ord" ||
  strEq cls "FastPrelude.Show" || strEq cls "FastPrelude.Read" ||
  strEq cls "FastPrelude.Enum" || strEq cls "FastPrelude.Bounded"

-- Default unresolved numeric / string metas that will not be quantified in this group.
-- Honors per-module `default (T1, T2, ...)` per Haskell 2010 Ch. 4.3.4; falls back to
-- (Int, Double) when no `default` declaration is present.
defaultNumbers :: Tables -> Maybe [Ty] -> [Int] -> InferState -> InferState
defaultNumbers tbl mModDefaults keep (InferState sub next wanted) =
  let cenv = tblClasses tbl
      -- Collect all single-parameter class constraints per unresolved meta
      collectMetaCs mp (_, IsIn cls tys) =
        case tys of
          [ty] ->
            case applySubst sub ty of
              TMeta m ->
                if elemInt m keep then mp
                else case imLookup m mp of
                       Just cs -> if elemStr cls cs then mp else imInsert m (cls : cs) mp
                       Nothing -> imInsert m [cls] mp
              _ -> mp
          _ -> mp
      metaCs = foldl collectMetaCs imEmpty wanted
      cands = case mModDefaults of
                Just ts -> ts
                Nothing -> [tyInt, TCon "Double" []]
      pickCand _ [] = Nothing
      pickCand cs (t : rs) =
        if all (\cls -> hasGroundInstance cenv (IsIn cls [t])) cs
        then Just t
        else pickCand cs rs
      chooseNum defaults (m, cs) =
        if any isNumericClass cs then
          case pickCand cs cands of
            Just t  -> imInsert m t defaults
            Nothing -> defaults
        else defaults
      numDefaults = foldl chooseNum imEmpty (imToList metaCs)
      chooseStr defaults (_, IsIn cls tys) =
        case tys of
          [ty] ->
            if strEq cls "FastPrelude.IsString" || strEq cls "FastPrelude.PutStr" then
              case applySubst sub ty of
                TMeta m -> if elemInt m keep || imMember m defaults then defaults
                           else imInsert m tyStr defaults
                TApp (TMeta m) _ -> if elemInt m keep || imMember m defaults then defaults
                                    else imInsert m (TCon "[]" []) defaults
                _ -> defaults
            else defaults
          _ -> defaults
      defaults = foldl chooseStr numDefaults wanted
  in InferState (foldl (\s (m, t) -> imInsert m t s) sub (imToList defaults)) next wanted

inferContext :: ClassEnv -> InferState -> IntMap Ty -> [Str] -> Maybe [Pred] -> [Pred]
inferContext env (InferState sub _ wanted) genMap tvs declared =
  let givens = case declared of { Just ps -> ps; Nothing -> [] }
      add loc acc p =
        if not (null (freeMetasPred p)) || any (\v -> not (elemStr v tvs)) (freeTyVarsPred p)
        then dieLoc loc (strAppend "ambiguous class constraint: " (showPred p))
        else case declared of
               Just _ -> dieLoc loc (strAppend "missing constraint: " (showPred p))
               Nothing -> if any (\q -> impliesPred env q p) acc then acc
                          else p : filter (\q -> not (impliesPred env p q)) acc
      solve acc (loc, IsIn cls tys) =
        let ts = map (\ty -> substMetaTy genMap (applySubst sub ty)) tys
        in foldl (add loc) acc (reducePred env loc givens (IsIn cls ts))
  in foldl solve givens wanted

checkPrimSigs :: Tables -> [(Str, Str)] -> Bool
checkPrimSigs _   []          = True
checkPrimSigs tbl ((g, _) : r) =
  case lookupSig tbl g of
    Just _  -> checkPrimSigs tbl r
    Nothing -> die (strAppend "missing type signature for primitive: " g)

inferOneGlobal :: CoreProg -> Str -> CoreProg
inferOneGlobal cp@(CoreProg tbl gs nextId sigs) g =
  if smMember g gs then cp
  else case smLookup g (tblFcns tbl) of
         Just entry ->
           inferSCC "" False [(g, entry)] tbl gs nextId sigs
         Nothing -> cp

inferAllGlobals :: Str -> Tables -> CoreProg
inferAllGlobals prefix = inferGlobals prefix (isTrustedLibrary prefix)

-- The inventory probe can force checking every library body or defer a
-- host's signed definitions without changing which files are trusted.
inferGlobals :: Str -> (Str -> SLoc -> Bool) -> Tables -> CoreProg
inferGlobals prefix defer original =
  let (tbl0, contracts) = effectTables prefix original
  in if not (checkPrimSigs tbl0 (smToList (tblPrims tbl0)))
  then CoreProg tbl0 smEmpty 1 contracts
  else
    let isLazyStdlib (g, (loc, _)) = defer g loc && smMember g (tblSigs tbl0)
        fcnList = filter (\x -> not (isLazyStdlib x)) (smToList (tblFcns tbl0))
        n = length fcnList
        -- A signed callee already has its full scheme. Only unsigned
        -- callees tie the knot of a monomorphic inference group.
        nameToIdx = foldl (\m (i, (nm, _)) -> if smMember nm (tblSigs tbl0) then m else smInsert nm i m)
                          smEmpty (zipIdx fcnList)
        adj = map (\(i, (_, (_, eqns))) ->
                     let deps = collectDeclsDeps eqns
                         idxs = foldl (\acc d ->
                                         case smLookup d nameToIdx of
                                           Just j  -> j : acc
                                           Nothing -> acc)
                                      [] deps
                     in (i, nubInt (reverse idxs)))
                  (zipIdx fcnList)
        sccs = stronglyConnCompInt n adj
        processAll [] cp@(CoreProg tbl _ _ sigs) =
          let _ = checkActionExports tbl sigs (tblForeignExports original) in cp
        processAll (scc:rest) (CoreProg tbl gs nextId sigs) =
          let members = case scc of
                          AcyclicSCC i  -> [nth fcnList i]
                          CyclicSCC  is -> map (\i -> nth fcnList i) is
              checkRows = not (all (\(g,(loc,_)) -> isTrustedLibrary prefix g loc) members)
          in processAll rest (inferSCC prefix checkRows members tbl gs nextId sigs)
    in processAll sccs (CoreProg tbl0 smEmpty 1 contracts)

inferSCC :: Str -> Bool -> [(Str, (SLoc, [Decl]))] -> Tables -> StrMap (Scheme, Exp) -> Int -> EffectSigs -> CoreProg
inferSCC prefix checkRows members tbl0 gs0 nextId0 contracts =
  let -- 1. Assign fresh metas to unsigned globals in this SCC
      prep [] t meta uns = (t, meta, reverse uns)
      prep ((g, _) : rs) t meta uns =
        case lookupSig t g of
          Just _  -> prep rs t meta uns
          Nothing ->
            let t1 = insertSig g (Scheme [] [] (TMeta meta)) t
            in prep rs t1 (meta + 1) ((g, meta) : uns)
      (tbl1, meta1, unsList) = prep members tbl0 0 []
      -- 2. Desugar all members in this SCC
      desugarAll [] st acc = (reverse acc, st)
      desugarAll ((g, (loc, eqns)) : rs) st acc =
        let (e, st1) = convTopEqns tbl1 loc eqns st
        in desugarAll rs st1 ((g, loc, e) : acc)
      (rawItems, convSt1) = desugarAll members (ConvState nextId0 meta1) []
      -- 3. Infer all members with shared InferState
      sccGivens = concatMap (\(g, _) -> case lookupSig tbl0 g of { Just (Scheme _ ps _) -> ps; Nothing -> [] }) members
      inferAll [] s acc = (reverse acc, s)
      inferAll ((g, loc, e) : rs) s acc =
        let sigTy = case lookupSig tbl1 g of
                      Just (Scheme _ _ ty) -> ty
                      Nothing      -> dieLoc loc (strAppend "internal error: missing sig for " g)
            s1 = unifyAt loc (eTy e) sigTy s
            (e1, s2) = inferExp tbl1 sccGivens [] e s1
        in inferAll rs s2 ((g, loc, e1) : acc)
      (inferredItems, inferred0) = inferAll rawItems (InferState emptySubst (csNextMeta convSt1) []) []
      -- 3b. Improve metas via type equalities (~) and functional dependencies
      InferState subA nextA wantedA = inferred0
      subImp1 = improveWanted (tblClasses tbl1) sccGivens subA wantedA
      inferred = InferState subImp1 nextA wantedA
      -- 4. Generalize unsigned globals (if any)
      sccMod = case members of
                 ((g, _) : _) -> qnameMod (splitCanonQName g)
                 []           -> Nothing
      mModDefaults = case sccMod of
                       Just mn -> smLookup mn (tblDefaults tbl1)
                       Nothing -> Nothing
      allFreeMs = nubInt (concatMap (\(_, m) -> freeMetasTy (applySubst (isSubst inferred) (TMeta m))) unsList)
      InferState subDef nextDef wantedDef = defaultNumbers tbl1 mModDefaults allFreeMs inferred
      subImp2 = improveWanted (tblClasses tbl1) sccGivens subDef wantedDef
      infSt1 = InferState subImp2 nextDef wantedDef
      sub = isSubst infSt1
      genMap = foldl (\mp (k, m) -> imInsert m (TVar (strAppend "$a" (showInt k))) mp) imEmpty (zipIdx allFreeMs)
      finalizeUns (t, patch) (g, m) =
        let ty0   = applySubst sub (TMeta m)
            genTy = zonkAndGenTy sub genMap ty0
            tvs   = freeTyVarsTy genTy
            ctx   = inferContext (tblClasses t) infSt1 genMap tvs Nothing
            t1    = insertSig g (Scheme tvs ctx genTy) t
            p1    = smInsert g (map TVar tvs) patch
        in (t1, p1)
      (tbl2, patchMap) = foldl finalizeUns (tbl1, smEmpty) unsList
      -- 5. Zonk and store all members
      storeOne gs (g, loc, e) =
        let sig = case lookupSig tbl0 g of
                    Just (Scheme vs ctx ty) ->
                      Scheme vs (inferContext (tblClasses tbl0) infSt1 genMap vs (Just ctx)) ty
                    Nothing -> case lookupSig tbl2 g of
                                 Just s  -> s
                                 Nothing -> dieLoc loc (strAppend "internal error: missing finalized sig for " g)
            ze = zonkExp False sub genMap patchMap e
        in smInsert g (sig, ze) gs
      gs1 = foldl storeOne gs0 inferredItems
      typed (g, _, e) =
        case smLookup g gs1 of
          Just (sc,_) -> (g, sc, zonkExp True sub genMap patchMap e)
          Nothing -> die "missing typed definition"
      rows = if checkRows then checkActionGroup prefix tbl2 contracts (map typed inferredItems) else contracts
  in CoreProg tbl2 gs1 (csNextId convSt1) rows
