module Fhs.Types where
import Fhs.Util
import Fhs.StrMap
import Fhs.IntMap
import Fhs.Syntax

-- =========================================================================
-- Core Types (Ty), TypeEnv, Unification, and MIR Types (MTy / Layout)
-- =========================================================================

data Ty
  = TCon Str [Ty]
  | TFun Ty Ty
  | TApp Ty Ty
  | TVar Str
  | TMeta Int

mkTApp :: Ty -> Ty -> Ty
mkTApp (TCon c as) b =
  if strEq c "->" && length as == 1 then TFun (head as) b
  else TCon c (as ++ [b])
mkTApp a b = TApp a b

splitTApp :: Ty -> Maybe (Ty, Ty)
splitTApp (TApp a b)  = Just (a, b)
splitTApp (TFun a b)  = Just (TCon "->" [a], b)
splitTApp (TCon c as) =
  if null as then Nothing
  else Just (TCon c (init as), last as)
splitTApp _           = Nothing

tyHeadIsVar :: Ty -> Bool
tyHeadIsVar (TVar _)   = True
tyHeadIsVar (TMeta _)  = True
tyHeadIsVar (TApp a _) = tyHeadIsVar a
tyHeadIsVar _          = False

tyConInt, tyConChar, tyConBool, tyConUnit, tyConStr, tyConRef, tyConList, tyConWorld :: Str
tyConInt   = "Int"
tyConChar  = "Char"
tyConBool  = "Bool"
tyConUnit  = "()"
tyConStr   = "Str"
tyConRef   = "Ref"
tyConList  = "[]"
tyConWorld = "FastPrelude.World"

tyInt, tyChar, tyBool, tyUnit, tyWorld, tyStr :: Ty
tyInt   = TCon tyConInt []
tyChar  = TCon tyConChar []
tyBool  = TCon tyConBool []
tyUnit  = TCon tyConUnit []
tyWorld = TCon tyConWorld []
tyStr   = TCon tyConStr []

isRowTy :: Ty -> Bool
isRowTy (TCon "$Row" _) = True
isRowTy (TCon "$NamedRow" _) = True
isRowTy _ = False

unwrapNamedRow :: Ty -> Ty
unwrapNamedRow (TCon "$NamedRow" [_, inner]) = unwrapNamedRow inner
unwrapNamedRow t = t

rowAliasName :: Ty -> Maybe Str
rowAliasName (TCon "$NamedRow" [TCon nm [], _]) = Just nm
rowAliasName _ = Nothing

tyEq :: Ty -> Ty -> Bool
tyEq (TCon "$NamedRow" [_, a]) b = tyEq a b
tyEq a (TCon "$NamedRow" [_, b]) = tyEq a b
tyEq (TCon c1 as1) (TCon c2 as2) = strEq c1 c2 && tyListEq as1 as2
tyEq (TFun a1 b1)  (TFun a2 b2)  = tyEq a1 a2 && tyEq b1 b2
tyEq (TApp a1 b1)  (TApp a2 b2)  = tyEq a1 a2 && tyEq b1 b2
tyEq (TVar a)      (TVar b)      = strEq a b
tyEq (TMeta a)     (TMeta b)     = a == b
tyEq _             _             = False

tyListEq :: [Ty] -> [Ty] -> Bool
tyListEq []     []     = True
tyListEq (x:xs) (y:ys) = tyEq x y && tyListEq xs ys
tyListEq _      _      = False

showTy :: Ty -> Str
showTy (TCon "$Effect" [row, a]) = strConcat ["(Effect ", showTy row, " ", showTy a, ")"]
showTy (TCon "$NamedRow" [TCon nm [], _]) = nm
showTy (TCon "$RowAlias" [t]) = showTy t
showTy (TCon "$RowMember" [t]) = showTy t
showTy (TCon "$Row" xs) = strConcat ["[", strJoin ", " (map showRowMember xs), "]"]
showTy (TCon c [])   = c
showTy (TCon c args) = strConcat ["(", c, strConcat (map (\a -> strAppend " " (showTy a)) args), ")"]
showTy (TFun a b)    = strConcat ["(", showTy a, " -> ", showTy b, ")"]
showTy (TApp a b)    = strConcat ["(", showTy a, " ", showTy b, ")"]
showTy (TVar v)      = v
showTy (TMeta n)     = strAppend "?m" (showInt n)

showRowMember :: Ty -> Str
showRowMember (TCon c []) = if strStartsWith "$" c then strDrop 1 c else c
showRowMember t = showTy t

-- IO is the runtime shape, not the identity of an effect. The row
-- constraints are checked separately on the same typed Core tree.
eraseEffects :: Ty -> Ty
eraseEffects (TCon "$Effect" (_:args)) = TCon "FastPrelude.IO" (map eraseEffects args)
eraseEffects (TCon c ts) = TCon c (map eraseEffects ts)
eraseEffects (TFun a b) = TFun (eraseEffects a) (eraseEffects b)
eraseEffects (TApp a b) = mkTApp (eraseEffects a) (eraseEffects b)
eraseEffects t = t

hasAction :: Ty -> Bool
hasAction (TCon c ts) = strEq c "FastPrelude.IO" || strEq c "$Effect" || any hasAction ts
hasAction (TFun a b) = hasAction a || hasAction b
hasAction (TApp a b) = hasAction a || hasAction b
hasAction _ = False

data ActionCap
  = CapKnown Int
  | CapUnrestricted

rowBitsIn :: [Str] -> Ty -> Int
rowBitsIn names (TCon "$NamedRow" [_, inner]) = rowBitsIn names inner
rowBitsIn names (TCon "$Row" xs) = foldl (\n x -> orI n (rowBitsIn names x)) 0 xs
rowBitsIn names (TCon label []) =
  if strStartsWith "$" label then effectLabelBitIn names (strDrop 1 label) else 0
rowBitsIn _ _ = 0

rowBits :: Ty -> Int
rowBits = rowBitsIn effectLabelNames

hasTopTy :: Ty -> Bool
hasTopTy (TCon "$Top" []) = True
hasTopTy (TCon _ ts) = any hasTopTy ts
hasTopTy (TFun a b) = hasTopTy a || hasTopTy b
hasTopTy (TApp a b) = hasTopTy a || hasTopTy b
hasTopTy _ = False

actionMask :: Ty -> ActionCap
actionMask (TFun _ res) = actionMask res
actionMask (TCon "$Effect" [row, _]) =
  if null (freeTyVarsTy row) && null (freeMetasTy row) && not (hasTopTy row)
  then CapKnown (rowBits row)
  else CapUnrestricted
actionMask (TCon "FastPrelude.IO" _) = CapUnrestricted
actionMask (TCon _ _) = CapKnown 0
actionMask _ = CapUnrestricted

tyArrows :: Ty -> ([Ty], Ty)
tyArrows (TFun a b) =
  let (as, r) = tyArrows b
  in (a : as, r)
tyArrows t = ([], t)

mkTFun :: [Ty] -> Ty -> Ty
mkTFun as r = foldr TFun r as

isFunTy :: Ty -> Bool
isFunTy (TFun _ _) = True
isFunTy _          = False

freeTyVarsTy :: Ty -> [Str]
freeTyVarsTy t =
  let go (TCon _ ts) acc = foldl (\a x -> go x a) acc ts
      go (TFun a b)  acc = go b (go a acc)
      go (TApp a b)  acc = go b (go a acc)
      go (TVar v)    acc = v : acc
      go (TMeta _)   acc = acc
  in nubStr (reverse (go t []))

freeMetasTy :: Ty -> [Int]
freeMetasTy t =
  let go (TCon _ ts) acc = foldl (\a x -> go x a) acc ts
      go (TFun a b)  acc = go b (go a acc)
      go (TApp a b)  acc = go b (go a acc)
      go (TVar _)    acc = acc
      go (TMeta n)   acc = n : acc
  in nubInt (reverse (go t []))

collectTConNames :: Ty -> [Str]
collectTConNames t =
  let go (TCon c ts) acc = foldl (\a x -> go x a) (c : acc) ts
      go (TFun a b)  acc = go b (go a acc)
      go (TApp a b)  acc = go b (go a acc)
      go (TVar _)    acc = acc
      go (TMeta _)   acc = acc
  in nubStr (reverse (go t []))

substTy :: [(Str, Ty)] -> Ty -> Ty
substTy [] t = t
substTy s  t =
  let go (TCon c ts) = TCon c (map go ts)
      go (TFun a b)  = TFun (go a) (go b)
      go (TApp a b)  = mkTApp (go a) (go b)
      go (TVar v)    = case lookupStr v s of { Just ty -> ty; Nothing -> TVar v }
      go (TMeta n)   = TMeta n
  in go t

substMetaTy :: IntMap Ty -> Ty -> Ty
substMetaTy m t =
  let go (TCon c ts) = TCon c (map go ts)
      go (TFun a b)  = TFun (go a) (go b)
      go (TApp a b)  = mkTApp (go a) (go b)
      go (TVar v)    = TVar v
      go (TMeta n)   = case imLookup n m of { Just ty -> ty; Nothing -> TMeta n }
  in go t

splitForallPType :: PType -> ([Str], [PConstraint], PType)
splitForallPType (PTForall _ vs ctx t) =
  let (vs2, ctx2, body) = splitForallPType t
  in (vs ++ vs2, ctx ++ ctx2, body)
splitForallPType t = ([], [], t)

-- Convert renamed surface PType -> raw Ty
ptypeToTy :: PType -> Ty
ptypeToTy (PTVar _ v)      = TVar v
ptypeToTy (PTCon _ q)      = TCon (showQName q) []
ptypeToTy (PTFun _ a b)    = TFun (ptypeToTy a) (ptypeToTy b)
ptypeToTy (PTList _ a)     = TCon tyConList [ptypeToTy a]
ptypeToTy (PTTuple _ [])   = tyUnit
ptypeToTy (PTTuple _ ts)   = TCon (tupleConName (length ts)) (map ptypeToTy ts)
ptypeToTy (PTApp _ a b)    = mkTApp (ptypeToTy a) (ptypeToTy b)
ptypeToTy (PTForall _ _ _ t) = ptypeToTy t
ptypeToTy (PTTag loc _) = dieLoc loc "promoted constructor outside an indexed signature"
ptypeToTy (PTNat loc _) = dieLoc loc "Nat expression outside an indexed signature"
ptypeToTy (PTArith loc _ _ _) = dieLoc loc "index arithmetic outside an indexed signature"
ptypeToTy (PTRequire loc _ _) = dieLoc loc "index constraint outside a checked signature"
ptypeToTy (PTDep loc _ _ _ _) = dieLoc loc "dependent binder outside a checked signature"
ptypeToTy (PTWild loc)     = dieLoc loc "wildcard '_' is only allowed in type applications (@_)"

-- Type synonyms & nominal newtype representations
-- Every newtype is a distinct nominal type during type inference and instance
-- selection; Spec unwraps newtypeReps to recover zero-cost runtime layouts.
data TypeEnv = TypeEnv (StrMap ([Str], Ty)) (StrMap ([Str], Ty))

emptyTypeEnv :: TypeEnv
emptyTypeEnv = TypeEnv smEmpty smEmpty

teSyns :: TypeEnv -> StrMap ([Str], Ty)
teSyns (TypeEnv s _) = s

newtypeReps :: TypeEnv -> StrMap ([Str], Ty)
newtypeReps (TypeEnv _ r) = r

expandTy :: SLoc -> TypeEnv -> Ty -> Ty
expandTy loc env ty0 =
  let go depth t =
        if depth > 50 then dieLoc loc "recursive type synonym"
        else case t of
               TFun a b -> TFun (go depth a) (go depth b)
               TApp a b ->
                 let a' = go depth a
                     b' = go depth b
                 in case mkTApp a' b' of
                      TCon c args ->
                        if smMember c (teSyns env) then go (depth + 1) (TCon c args)
                        else TCon c args
                      res -> res
               TVar v   -> TVar v
               TMeta n  -> TMeta n
               TCon "$RowAlias" [inner] ->
                 let inner' = go depth inner
                 in case inner' of
                      TCon "$Row" _ -> inner'
                      TCon "$NamedRow" _ -> inner'
                      TVar _ -> inner'
                      TMeta _ -> inner'
                      _ -> TCon "$RowAlias" [inner']
               TCon "$RowMember" [inner] ->
                 let inner' = go depth inner
                 in case inner' of
                      TCon "$Row" _ -> inner'
                      TCon "$NamedRow" _ -> inner'
                      _ -> TCon "$RowMember" [inner']
               TCon c args ->
                 let args' = map (go depth) args
                 in case smLookup c (teSyns env) of
                      Just (params, rhs) ->
                        let n = length params
                        in if length args' < n
                           then dieLoc loc (strAppend "partially applied type synonym: " c)
                           else
                             let (used, extra) = splitAt n args'
                                 inst = substTy (zip params used) rhs
                                 res = go (depth + 1) (foldl mkTApp inst extra)
                             in if null params && null extra && isRowTy res
                                then TCon "$NamedRow" [TCon c [], unwrapNamedRow res]
                                else res
                      Nothing -> TCon c args'
  in go 0 ty0

unwrapRepTy :: TypeEnv -> Ty -> Ty
unwrapRepTy te ty0 =
  let go depth t =
        if depth > 50 then die (strAppend "recursive newtype: " (showTy t))
        else case t of
               TCon "$Effect" [_, a] -> go depth (TCon "FastPrelude.IO" [a])
               TCon c args ->
                 case smLookup c (newtypeReps te) of
                   Just (vs, rep) ->
                     if length args == length vs
                     then go (depth + 1) (expandTy noLoc te (substTy (zip vs args) rep))
                     else t
                   Nothing -> t
               _ -> t
  in go 0 ty0

repArrows :: TypeEnv -> Ty -> ([Ty], Ty)
repArrows te ty =
  case unwrapRepTy te ty of
    TFun a b ->
      let (as, r) = repArrows te b
      in (a : as, r)
    t -> ([], t)

isRepFunTy :: TypeEnv -> Ty -> Bool
isRepFunTy te ty = isFunTy (unwrapRepTy te ty)

data Pred = IsIn Str [Ty]
data Scheme = Scheme [Str] [Pred] Ty

isRowPred :: Pred -> Bool
isRowPred (IsIn cls _) = isRowPredName cls

splitRowPreds :: [Pred] -> ([Pred], [Pred])
splitRowPreds ps =
  let go [] rs cs = (reverse rs, reverse cs)
      go (p:rest) rs cs =
        if isRowPred p then go rest (p:rs) cs else go rest rs (p:cs)
  in go ps [] []

showPred :: Pred -> Str
showPred (IsIn "$Subset" [r1, r2]) = strConcat ["Subset ", showTy r1, " ", showTy r2]
showPred (IsIn "$Has" [lbl, r]) = strConcat ["Has ", showRowMember lbl, " ", showTy r]
showPred (IsIn "$Lacks" [lbl, r]) = strConcat ["Lacks ", showRowMember lbl, " ", showTy r]
showPred (IsIn cls tys) = strConcat [cls, " ", strJoin " " (map showTy tys)]

predEq :: Pred -> Pred -> Bool
predEq (IsIn c1 ts1) (IsIn c2 ts2) = strEq c1 c2 && tyListEq ts1 ts2

substPred :: [(Str, Ty)] -> Pred -> Pred
substPred sub (IsIn cls tys) = IsIn cls (map (substTy sub) tys)

freeTyVarsPred :: Pred -> [Str]
freeTyVarsPred (IsIn _ tys) = nubStr (concatMap freeTyVarsTy tys)

freeMetasPred :: Pred -> [Int]
freeMetasPred (IsIn _ tys) = nubInt (concatMap freeMetasTy tys)

contextPredsRaw :: TypeEnv -> [PConstraint] -> [Pred]
contextPredsRaw env = map (\(PConstraint loc cls pts) ->
  IsIn (showQName cls) (map (\pt -> expandTy loc env (ptypeToTy pt)) pts))

contextPreds :: TypeEnv -> [Str] -> [PConstraint] -> [Pred]
contextPreds env vs = map (\(PConstraint loc cls pts) ->
  let tys = map (\pt -> expandTy loc env (ptypeToTy pt)) pts
      fvs = nubStr (concatMap freeTyVarsTy tys)
      checkVar v = if elemStr v vs then () else dieLoc loc (strAppend "ambiguous constraint variable: " v)
      _ = map checkVar fvs
  in IsIn (showQName cls) tys)

ptypeToScheme :: SLoc -> TypeEnv -> [PConstraint] -> PType -> Scheme
ptypeToScheme loc env ctx pt =
  let (qvs, fctx, body) = splitForallPType pt
      _ = if any isIndexBinder qvs then dieLoc loc "unchecked Nat binder outside a dependent signature" else ()
      allCtx = ctx ++ fctx
      ty = expandTy loc env (ptypeToTy body)
      preds = contextPredsRaw env allCtx
      vs = nubStr (freeTyVarsTy ty ++ concatMap freeTyVarsPred preds)
  in Scheme vs preds ty

-- =========================================================================
-- Kinds & Kind Unification
-- =========================================================================

data Kind
  = KStar
  | KRow
  | KArr Kind Kind
  | KMeta Int

showKind :: Kind -> Str
showKind KStar      = "*"
showKind KRow       = "Row"
showKind (KArr a b) = strConcat ["(", showKind a, " -> ", showKind b, ")"]
showKind (KMeta n)  = strAppend "?k" (showInt n)

kindEq :: Kind -> Kind -> Bool
kindEq KStar KStar = True
kindEq KRow KRow = True
kindEq (KArr a1 b1) (KArr a2 b2) = kindEq a1 a2 && kindEq b1 b2
kindEq (KMeta a) (KMeta b) = a == b
kindEq _ _ = False

mkKArr :: [Kind] -> Kind -> Kind
mkKArr ks r = foldr KArr r ks

applyKindSubst :: IntMap Kind -> Kind -> Kind
applyKindSubst s (KMeta n) =
  case imLookup n s of
    Just k  -> applyKindSubst s k
    Nothing -> KMeta n
applyKindSubst s (KArr a b) = KArr (applyKindSubst s a) (applyKindSubst s b)
applyKindSubst _ KStar      = KStar
applyKindSubst _ KRow       = KRow

zonkKind :: IntMap Kind -> Kind -> Kind
zonkKind s (KMeta n) =
  case imLookup n s of
    Just k  -> zonkKind s k
    Nothing -> KStar
zonkKind s (KArr a b) = KArr (zonkKind s a) (zonkKind s b)
zonkKind _ KStar      = KStar
zonkKind _ KRow       = KRow

occursKind :: Int -> Kind -> Bool
occursKind n (KMeta m)  = n == m
occursKind n (KArr a b) = occursKind n a || occursKind n b
occursKind _ KStar      = False
occursKind _ KRow       = False

unifyKind :: Kind -> Kind -> IntMap Kind -> Either Str (IntMap Kind)
unifyKind k1 k2 s =
  let go KStar KStar st = Right st
      go KRow KRow st = Right st
      go (KMeta a) (KMeta b) st =
        if a == b then Right st else Right (imInsert a (KMeta b) st)
      go (KMeta a) k st =
        if occursKind a k then Left (strConcat ["infinite kind: ", showKind (KMeta a), " ~ ", showKind k])
        else Right (imInsert a k st)
      go k (KMeta b) st =
        if occursKind b k then Left (strConcat ["infinite kind: ", showKind k, " ~ ", showKind (KMeta b)])
        else Right (imInsert b k st)
      go (KArr a1 b1) (KArr a2 b2) st =
        case unifyKind a1 a2 st of
          Left err  -> Left err
          Right st1 -> unifyKind b1 b2 st1
      go a b _ = Left (strConcat [showKind a, " vs ", showKind b])
  in go (applyKindSubst s k1) (applyKindSubst s k2) s

-- =========================================================================
-- Unification
-- =========================================================================

type Subst = IntMap Ty

emptySubst :: Subst
emptySubst = imEmpty

-- Reuse immutable leaves. Substitution preserves unresolved metas,
-- whereas zonking still maps them to unit. Compound types must recurse.
applySubst :: Subst -> Ty -> Ty
applySubst s original@(TMeta n) =
  case imLookup n s of
    Just t  -> applySubst s t
    Nothing -> original
applySubst _ original@(TCon _ []) = original
applySubst s (TCon c ts) = TCon c (map (applySubst s) ts)
applySubst s (TFun a b)  = TFun (applySubst s a) (applySubst s b)
applySubst s (TApp a b)  = mkTApp (applySubst s a) (applySubst s b)
applySubst _ original@(TVar _) = original

-- Follow inference bindings first. Generalization maps only residual
-- metas to rigid variables. All other unsolved metas default to unit.
zonkAndGenTy :: Subst -> IntMap Ty -> Ty -> Ty
zonkAndGenTy s gen (TMeta n) =
  case imLookup n s of
    Just t  -> zonkAndGenTy s gen t
    Nothing -> case imLookup n gen of
      Just t -> zonkTy emptySubst t
      Nothing -> tyUnit
zonkAndGenTy _ _ original@(TCon _ []) = original
zonkAndGenTy s gen (TCon c ts) = TCon c (map (zonkAndGenTy s gen) ts)
zonkAndGenTy s gen (TFun a b)  = TFun (zonkAndGenTy s gen a) (zonkAndGenTy s gen b)
zonkAndGenTy s gen (TApp a b)  = mkTApp (zonkAndGenTy s gen a) (zonkAndGenTy s gen b)
zonkAndGenTy _ _ original@(TVar _) = original

zonkTy :: Subst -> Ty -> Ty
zonkTy s = zonkAndGenTy s imEmpty

occursMeta :: Int -> Ty -> Bool
occursMeta n (TMeta m)   = n == m
occursMeta n (TCon _ ts) = any (occursMeta n) ts
occursMeta n (TFun a b)  = occursMeta n a || occursMeta n b
occursMeta n (TApp a b)  = occursMeta n a || occursMeta n b
occursMeta _ (TVar _)    = False

unify :: Ty -> Ty -> Subst -> Either Str Subst
unify t1 t2 s =
  let go (TMeta a) (TMeta b) st =
        if a == b then Right st else Right (imInsert a (TMeta b) st)
      go (TMeta a) t st =
        if occursMeta a t then Left (strConcat ["infinite type: ", showTy (TMeta a), " ~ ", showTy t])
        else Right (imInsert a t st)
      go t (TMeta b) st =
        if occursMeta b t then Left (strConcat ["infinite type: ", showTy t, " ~ ", showTy (TMeta b)])
        else Right (imInsert b t st)
      go (TVar a) (TVar b) st =
        if strEq a b then Right st
        else Left (strConcat [showTy (TVar a), " vs ", showTy (TVar b)])
      go (TFun a1 b1) (TFun a2 b2) st =
        case unify a1 a2 st of
          Left err  -> Left err
          Right st1 -> unify b1 b2 st1
      go (TCon c1 as1) (TCon c2 as2) st =
        if strEq c1 c2 && length as1 == length as2
        then unifyList as1 as2 st
        else Left (strConcat [showTy (TCon c1 as1), " vs ", showTy (TCon c2 as2)])
      go (TApp a1 b1) t2' st =
        case splitTApp t2' of
          Just (a2, b2) ->
            case unify a1 a2 st of
              Left err  -> Left err
              Right st1 -> unify b1 b2 st1
          Nothing -> Left (strConcat [showTy (TApp a1 b1), " vs ", showTy t2'])
      go t1' (TApp a2 b2) st =
        case splitTApp t1' of
          Just (a1, b1) ->
            case unify a1 a2 st of
              Left err  -> Left err
              Right st1 -> unify b1 b2 st1
          Nothing -> Left (strConcat [showTy t1', " vs ", showTy (TApp a2 b2)])
      go a b _ = Left (strConcat [showTy a, " vs ", showTy b])

      unifyList []     []     st = Right st
      unifyList (x:xs) (y:ys) st =
        case unify x y st of
          Left err  -> Left err
          Right st1 -> unifyList xs ys st1
      unifyList _ _ _ = Left "type argument count mismatch"
  in go (applySubst s t1) (applySubst s t2) s

-- =========================================================================
-- Constructor / Data info
-- =========================================================================

-- ConInfo name typeName tyVars tag fields allCons isNewtype fieldNames isRecord rank2Vars dataCtx
data ConInfo = ConInfo Str Str [Str] Int [Ty] [Str] Bool [Maybe Str] Bool [Str] [Pred]

ciName :: ConInfo -> Str
ciName (ConInfo n _ _ _ _ _ _ _ _ _ _) = n

ciType :: ConInfo -> Str
ciType (ConInfo _ t _ _ _ _ _ _ _ _ _) = t

ciTyVars :: ConInfo -> [Str]
ciTyVars (ConInfo _ _ vs _ _ _ _ _ _ _ _) = vs

ciTag :: ConInfo -> Int
ciTag (ConInfo _ _ _ tag _ _ _ _ _ _ _) = tag

ciFields :: ConInfo -> [Ty]
ciFields (ConInfo _ _ _ _ fs _ _ _ _ _ _) = fs

ciAll :: ConInfo -> [Str]
ciAll (ConInfo _ _ _ _ _ allCs _ _ _ _ _) = allCs

ciNewtype :: ConInfo -> Bool
ciNewtype (ConInfo _ _ _ _ _ _ nt _ _ _ _) = nt

ciFieldNames :: ConInfo -> [Maybe Str]
ciFieldNames (ConInfo _ _ _ _ _ _ _ fns _ _ _) = fns

ciIsRecord :: ConInfo -> Bool
ciIsRecord (ConInfo _ _ _ _ _ _ _ _ rec _ _) = rec

ciRank2Vars :: ConInfo -> [Str]
ciRank2Vars (ConInfo _ _ _ _ _ _ _ _ _ rks _) = rks

ciCtx :: ConInfo -> [Pred]
ciCtx (ConInfo _ _ _ _ _ _ _ _ _ _ ctx) = ctx

constructorType :: TypeEnv -> ConInfo -> [Ty] -> Ty
constructorType _ ci ts =
  let k = length (ciTyVars ci)
      (dTs, rkTs) = splitAt k ts
      sub = zip (ciTyVars ci) dTs ++ zip (ciRank2Vars ci) rkTs
      fields = map (substTy sub) (ciFields ci)
  in mkTFun fields (TCon (ciType ci) dTs)

-- DataInfo tyVars cons loc isBoxed
data DataInfo = DataInfo [Str] [Str] SLoc Bool

diTyVars :: DataInfo -> [Str]
diTyVars (DataInfo vs _ _ _) = vs

diCons :: DataInfo -> [Str]
diCons (DataInfo _ cs _ _) = cs

diLoc :: DataInfo -> SLoc
diLoc (DataInfo _ _ l _) = l

diBoxed :: DataInfo -> Bool
diBoxed (DataInfo _ _ _ b) = b

-- =========================================================================
-- Monomorphic / MIR Types and Layouts
-- =========================================================================

data FPWidth = F32 | F64

fpBits :: FPWidth -> Int
fpBits F32 = 32
fpBits F64 = 64

otherWidth :: FPWidth -> FPWidth
otherWidth F32 = F64
otherWidth F64 = F32

data ParMode = ParRange | ParChannel | ParMap | ParMapSum | ParRangeSum | ParWindowSum

-- Each active range callback gets one reusable, cache-line-aligned buffer.
windowScratchBytes :: Int
windowScratchBytes = 60 * 1024

parReadsWindows :: ParMode -> Bool
parReadsWindows ParWindowSum = True
parReadsWindows _ = False

parReadsList :: ParMode -> Bool
parReadsList ParMap = True
parReadsList ParMapSum = True
parReadsList mode = parReadsWindows mode

parReduces :: ParMode -> Bool
parReduces ParMapSum = True
parReduces ParRangeSum = True
parReduces mode = parReadsWindows mode

data MTy
  = MInt
  | MWide
  | MAtomic
  | MFloat FPWidth
  | MBool
  | MUnit
  | MStr
  | MData Int
  | MList Int
  | MBox Int
  | MRef MTy

mtyEq :: MTy -> MTy -> Bool
mtyEq MAtomic   MAtomic   = True
mtyEq MWide     MWide     = True
mtyEq MInt      MInt      = True
mtyEq (MFloat a) (MFloat b) = fpBits a == fpBits b
mtyEq MBool     MBool     = True
mtyEq MUnit     MUnit     = True
mtyEq MStr      MStr      = True
mtyEq (MData a) (MData b) = a == b
mtyEq (MList a) (MList b) = a == b
mtyEq (MBox a)  (MBox b)  = a == b
mtyEq (MRef a)  (MRef b)  = mtyEq a b
mtyEq _         _         = False

-- Layout name cons isBoxed
data Layout = Layout Str [(Str, [MTy])] Bool

lyName :: Layout -> Str
lyName (Layout n _ _) = n

lyCons :: Layout -> [(Str, [MTy])]
lyCons (Layout _ cs _) = cs

lyBoxed :: Layout -> Bool
lyBoxed (Layout _ _ b) = b

-- The builtin [] and (:) have reserved constructor names.
listElement :: Layout -> Maybe MTy
listElement (Layout _ [(nil, []), (cons, [et, MList _])] True) =
  if strEq nil "[]" && strEq cons ":" then Just et else Nothing
listElement _ = Nothing

boxedLayoutTy :: Layout -> Int -> MTy
boxedLayoutTy ly i = case listElement ly of { Just _ -> MList i; Nothing -> MBox i }

boxedLayoutIndex :: MTy -> Int
boxedLayoutIndex (MBox i) = i
boxedLayoutIndex (MList i) = i
boxedLayoutIndex t = die (strAppend "expected a boxed layout: " (showMTy t))

isScalarMTy :: MTy -> Bool
isScalarMTy (MData _) = False
isScalarMTy _         = True

passByVal :: [Layout] -> MTy -> Bool
passByVal ls ty = isScalarMTy ty || mtySize ls ty <= 128

isRegionFree :: [Layout] -> MTy -> Bool
isRegionFree _  MAtomic   = False
isRegionFree _  MWide     = True
isRegionFree _  MInt      = True
isRegionFree _  (MFloat _) = True
isRegionFree _  MBool     = True
isRegionFree _  MUnit     = True
isRegionFree _  MStr      = False
isRegionFree _  (MList _) = False
isRegionFree _  (MBox _)  = False
isRegionFree _  (MRef _)  = False
isRegionFree ls (MData i) =
  all (\(_, fs) -> all (isRegionFree ls) fs) (lyCons (nth ls i))

showMTy :: MTy -> Str
showMTy MAtomic   = "atomic"
showMTy MWide     = "i128"
showMTy MInt      = "i64"
showMTy (MFloat F32) = "f32"
showMTy (MFloat F64) = "f64"
showMTy MBool     = "bool"
showMTy MUnit     = "unit"
showMTy MStr      = "str"
showMTy (MData i) = strAppend "L" (showInt i)
showMTy (MList i) = strConcat ["list(L", showInt i, ")"]
showMTy (MBox i)  = strConcat ["box(L", showInt i, ")"]
showMTy (MRef t)  = strConcat ["ref(", showMTy t, ")"]

mtySize :: [Layout] -> MTy -> Int
mtySize _  MAtomic   = 8
mtySize _  MWide     = 16
mtySize _  MInt      = 8
mtySize _  (MFloat _) = 8  -- conservative aligned slot size, as for Bool
mtySize _  MBool     = 8
mtySize _  MUnit     = 8
mtySize _  MStr      = 16
mtySize _  (MList _) = 16
mtySize _  (MBox _)  = 8
mtySize _  (MRef _)  = 8
mtySize ls (MData i) = layoutSize ls i

layoutHasTag :: Layout -> Bool
layoutHasTag ly = length (lyCons ly) > 1

layoutPayloadCons :: Layout -> [(Int, [MTy])]
layoutPayloadCons ly = filter (\(_, fs) -> not (null fs)) (zipIdx (map snd (lyCons ly)))

layoutIsUnion :: Layout -> Bool
layoutIsUnion ly = length (layoutPayloadCons ly) > 1

layoutSize :: [Layout] -> Int -> Int
layoutSize ls i =
  let ly = nth ls i
      conBytes fs = sum (map (mtySize ls) fs)
      maxFields = foldl (\m (_, fs) -> max m (conBytes fs)) 0 (lyCons ly)
  in (if layoutHasTag ly then 8 else 0) + maxFields

-- One description drives primitive validation and LLVM instruction selection.
data FPOp = FPBinary Str | FPCompare Str | FPNeg | FPAbs | FPSqrt | FPFromInt | FPConvert
          | FPTruncate | FPParse | FPRead | FPPrint | FPShow

floatPrim :: Str -> Maybe (FPWidth, FPOp)
floatPrim p =
  let op w =
        let name = strDrop 9 p
            found instr = Just (w, instr)
        in if strEq name "add" then found (FPBinary "fadd")
           else if strEq name "sub" then found (FPBinary "fsub")
           else if strEq name "mul" then found (FPBinary "fmul")
           else if strEq name "div" then found (FPBinary "fdiv")
           else if elemStr name ["oeq", "une", "olt", "ole", "ogt", "oge"] then found (FPCompare name)
           else if strEq name "neg" then found FPNeg
           else if strEq name "abs" then found FPAbs
           else if strEq name "sqrt" then found FPSqrt
           else if strEq name "fromInt" then found FPFromInt
           else if strEq name "convert" then found FPConvert
           else if strEq name "truncate" then found FPTruncate
           else if strEq name "parse" then found FPParse
           else if strEq name "read" then found FPRead
           else if strEq name "print" then found FPPrint
           else if strEq name "show" then found FPShow
           else Nothing
  in if strStartsWith "fast.f32." p then op F32
     else if strStartsWith "fast.f64." p then op F64 else Nothing

floatPrimSig :: FPWidth -> FPOp -> ([MTy], MTy)
floatPrimSig w op =
  let t = MFloat w
  in case op of
       FPBinary _  -> ([t, t], t)
       FPCompare _ -> ([t, t], MBool)
       FPNeg       -> ([t], t)
       FPAbs       -> ([t], t)
       FPSqrt      -> ([t], t)
       FPFromInt   -> ([MInt], t)
       FPConvert   -> ([MFloat (otherWidth w)], t)
       FPTruncate  -> ([t], MInt)
       FPParse     -> ([MStr], t)
       FPRead      -> ([MUnit], t)
       FPPrint     -> ([t, MUnit], MUnit)
       FPShow      -> ([t], MStr)

-- Closed set shared by specialization, worker validation and codegen.
wideSig :: Str -> Maybe ([MTy], MTy)
wideSig op
  | strEq op "pack" = Just ([MInt, MInt], MWide)
  | elemStr op ["hi", "lo"] = Just ([MWide], MInt)
  | elemStr op ["sext", "zext"] = Just ([MInt], MWide)
  | elemStr op ["eq", "slt", "ult"] = Just ([MWide, MWide], MBool)
  | elemStr op ["shl", "lshr", "ashr"] = Just ([MWide, MInt], MWide)
  | elemStr op ["add", "sub", "mul", "and", "or", "xor", "sdiv", "srem", "udiv", "urem"] =
      Just ([MWide, MWide], MWide)
  | otherwise = Nothing

isWidePrim :: Str -> Bool
isWidePrim p = strStartsWith "fast.wide." p &&
               case wideSig (strDrop 10 p) of { Just _ -> True; _ -> False }

atomicAccesses :: [Str]
atomicAccesses = ["load", "acquire", "store", "release", "add", "exchange", "cas"]

atomicSig :: Str -> Maybe ([MTy], MTy)
atomicSig op
  | strEq op "new" = Just ([MInt, MInt, MUnit], MAtomic)
  | elemStr op ["load","acquire"] = Just ([MAtomic, MInt, MUnit], MInt)
  | elemStr op ["store","release"] = Just ([MAtomic, MInt, MInt, MUnit], MUnit)
  | elemStr op ["add","exchange"] = Just ([MAtomic, MInt, MInt, MUnit], MInt)
  | strEq op "cas" = Just ([MAtomic, MInt, MInt, MInt, MUnit], MInt)
  | otherwise = Nothing

isAtomicPrim :: Str -> Bool
isAtomicPrim p = strStartsWith "fast.atomic." p &&
                 case atomicSig (strDrop 12 p) of { Just _ -> True; _ -> False }
