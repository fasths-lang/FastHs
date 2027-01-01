module Fhs.Effects where
import Fhs.Util
import Fhs.StrMap
import Fhs.IntMap
import Fhs.Syntax
import Fhs.Types
import Fhs.Classes (emptyClassEnv)
import Fhs.Desugar
import Fhs.Loader (modNameToRelPaths)
import Fhs.EffectLib (LibraryContract(..), libraryContract)

-- Rows join named labels with skolem variables. Unrestricted IO is
-- distinct from even the union of all currently known labels.
data Bound
  = BoundKnown Int [Str]
  | BoundTop

-- Provenance metadata stays strictly inside the frontend checker and
-- never enters MIR or LLVM.
data EdgeReason
  = EdgePass SLoc Str Str        -- (useLoc, sourceExprName, targetCalleeName)
  | EdgeDecl SLoc Str Str        -- (declLoc, fnName, bodyExprName)
  | EdgeSubset SLoc Str (Maybe Str) -- (useLoc, calleeName, optional policy name)
  | EdgeHas SLoc Str Str         -- (useLoc, calleeName, required label name)
  | EdgeAnn SLoc Str             -- (annLoc, exprName)
  | EdgeBranch SLoc Str          -- (branchLoc, exprName)

data Inclusion = Inclusion SLoc EdgeReason Ty Ty

data LacksGoal = LacksGoal SLoc Int Str Ty Str

data RigidInfo = RigidInfo Int Int (Maybe Int)

data RelAssump = RelAssump Int [Str] Int [Str]

data AssumpEnv = AssumpEnv (StrMap RigidInfo) [RelAssump]

type WitnessStep = (SLoc, Str)

data RowState = RowState Int [Inclusion] [LacksGoal] AssumpEnv

type EffectSigs = StrMap Scheme
type RowEnv = [(Str, Scheme, Maybe WitnessStep)]

data MissTarget
  = MissBit Int Str
  | MissTop
  | MissVar Str

effectRowIn :: [Str] -> Int -> [Ty] -> Ty
effectRowIn _ bits [v] | bits == 0 = v
effectRowIn names bits tails =
  let labels = effectNamesInMask names bits
  in TCon "$Row" (map (\s -> TCon (strAppend "$" s) []) labels ++ tails)

effectRow :: Int -> [Ty] -> Ty
effectRow = effectRowIn effectLabelNames

-- An earlier -i directory cannot inherit installed library grants.
installedSource :: Str -> Str -> SLoc -> Bool
installedSource prefix g (SLoc file _ _) =
  case qnameMod (splitCanonQName g) of
    Nothing -> False
    Just name ->
      let (rel, _) = modNameToRelPaths name
      in not (strNull prefix) && strEq (strAppend prefix rel) file

rowVariables :: Ty -> [Str]
rowVariables (TCon "$Effect" (r:ts)) = freeTyVarsTy r ++ concatMap rowVariables ts
rowVariables (TCon _ ts) = concatMap rowVariables ts
rowVariables (TFun a b) = rowVariables a ++ rowVariables b
rowVariables (TApp a b) = rowVariables a ++ rowVariables b
rowVariables _ = []

schemeRowVariables :: Scheme -> [Str]
schemeRowVariables (Scheme _ ctx ty) =
  nubStr (rowVariables ty ++ concatMap freeTyVarsPred (fst (splitRowPreds ctx)))

eraseScheme :: Scheme -> Scheme
eraseScheme sc@(Scheme vs ctx ty) =
  let (rowCtx, classCtx) = splitRowPreds ctx
  in if not (elemStr "$Effect" (collectTConNames ty)) && null rowCtx then sc
     else
       let rows = schemeRowVariables sc
       in Scheme (filter (\v -> not (elemStr v rows)) vs) classCtx (eraseEffects ty)

-- Callbacks share a fresh tail. Only the result adds fixed labels.
refineScheme :: Str -> Scheme -> Scheme
refineScheme g sc@(Scheme vs ctx ty) =
  let apply mask poly =
        let tails = if poly then [TVar "$e"] else []
            callback (TCon "FastPrelude.IO" [a]) = TCon "$Effect" [effectRow 0 tails, a]
            callback (TFun a b) = TFun a (callback b)
            callback t = t
            grant (TFun a b) = TFun (if poly then callback a else a) (grant b)
            grant (TCon "FastPrelude.IO" [a]) = TCon "$Effect" [effectRow mask tails, a]
            grant _ = die (strAppend "invalid library effect contract for " g)
        in Scheme (vs ++ if poly then ["$e"] else []) ctx (grant ty)
  in case libraryContract g of
       LibraryUnclassified -> sc
       LibraryFixed mask -> apply mask False
       LibraryPolymorphic mask -> apply mask True

-- Never recover an effect from a World representation. Keep the full
-- surface contracts alongside the type shapes used for HM inference.
effectTables :: Str -> Tables -> (Tables, EffectSigs)
effectTables prefix (Tables te sigs fs ps cs ds ce fo md ex) =
  let prepare (t, rows) (g, sc@(Scheme _ ctx ty)) =
        let (rowCtx, _) = splitRowPreds ctx
            defLoc = case smLookup g fs of { Just (l, _) -> l; Nothing -> noLoc }
            _ = if null rowCtx then ()
                else case buildAssumpEnv rowCtx of
                       Left err -> dieLoc defLoc err
                       Right _ -> ()
        in if not (hasAction ty) && null rowCtx then (t, rows)
           else
             let r = case smLookup g fs of
                       Just (loc, _) | installedSource prefix g loc -> refineScheme g sc
                       _ -> case smLookup g ps of
                              Just p | elemStr p ["fast.f32.read","fast.f64.read","fast.f32.print","fast.f64.print"] -> refineScheme g sc
                              _ -> sc
                 t1 = if elemStr "$Effect" (collectTConNames ty) || not (null rowCtx)
                      then smInsert g (eraseScheme sc) t else t
             in (t1, smInsert g r rows)
      (erased, contracts) = foldl prepare (sigs, smEmpty) (smToList sigs)
      exports = map (\(l,c,n,t) -> (l,c,n,eraseEffects t)) ex
  in (Tables te erased fs ps cs ds ce fo md exports, contracts)

-- Check before dead definitions can be discarded. A pure call through
-- the C ABI must be an exact re-import of this program's own pure export.
checkBoundaries :: Str -> [Module] -> Tables -> Tables
checkBoundaries prefix mods tbl =
  let te = tblTypeEnv tbl
      sig l g = case lookupSig tbl g of
                  Just sc -> sc
                  Nothing -> dieLoc l (strAppend "missing signature for " g)
      exported ent ty (_, sym, g, t) =
        strEq sym ent && tyEq t ty && smMember g (tblFcns tbl) && not (smMember g (tblPrims tbl))
      -- A local C alias cannot advertise fewer effects than its exported
      -- entry point. Check aliases even when specialization never reaches them.
      match loc target declared =
        if not (tyEq (eraseEffects target) (eraseEffects declared))
        then dieLoc loc "conflicting foreign signatures"
        else checkContract loc target declared
      result t = snd (tyArrows t)
      payload (TCon "$Effect" [_,a]) = a
      payload (TCon "FastPrelude.IO" [a]) = a
      payload t = t
      -- Raw pointers can be cast or reconstructed from an address. Without
      -- provenance, any effectful local export can be re-entered dynamically.
      dynamic loc ty =
        case ty of
          TFun (TCon "Foreign.Ptr.FunPtr" [callback]) call ->
            let (params, ret) = tyArrows call
                expected = if hasAction (result callback) then call else mkTFun params (payload ret)
                _ = match loc callback expected
                checkTarget _ (_, _, _, t) =
                  let out = result t
                  in if hasAction out then checkContract loc out ret else ()
            in foldl checkTarget () (tblForeignExports tbl)
          _ -> dieLoc loc "foreign import dynamic requires FunPtr as first argument"
      checkAlias loc ent ty _ (_, sym, _, target) =
        if strEq ent sym then match loc target ty
        else if strStartsWith "&" ent && strEq (strDrop 1 ent) sym then
          case ty of
            TCon "Foreign.Ptr.FunPtr" [t] -> match loc target t
            _ -> dieLoc loc "foreign export address requires a matching FunPtr"
        else ()
      imported loc ent g pt =
        let ty = expandTy loc te (ptypeToTy pt)
            Scheme _ _ finalTy = sig loc g
            (args, res) = tyArrows ty
            address = null args && case res of
              TCon "Foreign.Ptr.Ptr" [_] -> True
              TCon "Foreign.Ptr.FunPtr" [_] -> True
              _ -> False
            allowed = if strStartsWith "&" ent then address else case res of
              TCon "FastPrelude.IO" [_] -> True
              TCon "$Effect" [row, _] -> andI (rowBits row) 128 /= 0 && null (freeTyVarsTy row)
              _ -> any (exported ent ty) (tblForeignExports tbl)
        in if not (tyEq ty finalTy) || smMember g (tblFcns tbl) then dieLoc loc "conflicting foreign signatures"
           else if not allowed then dieLoc loc "foreign import requires Effect [Foreign] or IO"
           else if strEq ent "dynamic" then dynamic loc ty
           else foldl (checkAlias loc ent ty) () (tblForeignExports tbl)
      nested _ d@(DEqn loc _ _ _) =
        case isPrimDecl d of
          Just (_, p) -> dieLoc loc (strConcat ["primitive '", p, "' is not supported in class or instance methods"])
          Nothing -> ()
      nested _ _ = ()
      check (DForeignImport loc _ ent g pt) = imported loc ent g pt
      check d@(DEqn loc g _ _) =
        case isPrimDecl d of
          Nothing -> ()
          Just (_, p) ->
            let Scheme vs ctx ty = sig loc g
                ok = (strEq p "fast.hostPlatform" && tyEq ty (TFun tyWorld tyInt)) ||
                     (strEq p "fast.decimalBits" && tyEq ty (mkTFun [tyInt, tyStr] tyInt))
            in if installedSource prefix g loc || (ok && null vs && null ctx) then ()
               else dieLoc loc (strConcat ["primitive '", p, "' is not supported outside the installed library"])
      check _ = ()
      checkModule (Module loc name _ _ items) =
        if strEq name "FastPrelude" && not (installedSource prefix "FastPrelude.IO" loc)
        then dieLoc loc "cannot replace the trusted FastPrelude"
        else
          let trusted = installedSource prefix (qualName name "module") loc
              member _ (DClass _ _ _ _ _ ds) = if trusted then () else foldl nested () ds
              member _ (DInstance _ _ _ _ ds) = if trusted then () else foldl nested () ds
              member _ d = check d
          in foldl member () items
      _ = foldl (\_ m -> checkModule m) () mods
  in tbl

-- =========================================================================
-- Bitmask Operations, Bounds and Rigid Row Predicate Entailment
-- =========================================================================

-- Width-independent bitwise difference: actual \ allowed.
maskRemainder :: Int -> Int -> Int
maskRemainder actual allowed = andI actual (xorI (-1) allowed)

maskSubset :: Int -> Int -> Bool
maskSubset actual allowed = maskRemainder actual allowed == 0

boundEmpty :: Bound
boundEmpty = BoundKnown 0 []

boundIsEmpty :: Bound -> Bool
boundIsEmpty (BoundKnown bits vs) = bits == 0 && null vs
boundIsEmpty BoundTop = False

boundEq :: Bound -> Bound -> Bool
boundEq BoundTop BoundTop = True
boundEq (BoundKnown a xs) (BoundKnown b ys) = a == b && length xs == length ys
boundEq _ _ = False

joinBound :: Bound -> Bound -> Bound
joinBound BoundTop _ = BoundTop
joinBound _ BoundTop = BoundTop
joinBound (BoundKnown a xs) (BoundKnown b ys) =
  BoundKnown (orI a b) (foldl (\rs v -> if elemStr v rs then rs else v:rs) xs ys)

lookupLower :: IntMap Bound -> Int -> Bound
lookupLower env k =
  case imLookup k env of
    Just b -> b
    Nothing -> boundEmpty

rowLower :: IntMap Bound -> Ty -> Bound
rowLower env (TMeta m) = lookupLower env m
rowLower _ (TVar v) = BoundKnown 0 [v]
rowLower _ (TCon "$Top" []) = BoundTop
rowLower env (TCon "$NamedRow" [_, inner]) = rowLower env inner
rowLower env (TCon "$Row" xs) = foldl (\b x -> joinBound b (rowLower env x)) boundEmpty xs
rowLower _ t@(TCon _ []) =
  let b = rowBits t
  in if b == 0 then die (strAppend "invalid effect label " (showTy t)) else BoundKnown b []
rowLower _ t = die (strAppend "invalid effect row " (showTy t))

directBound :: Ty -> Bound
directBound (TMeta _) = boundEmpty
directBound (TVar v) = BoundKnown 0 [v]
directBound (TCon "$Top" []) = BoundTop
directBound (TCon "$NamedRow" [_, inner]) = directBound inner
directBound (TCon "$Row" xs) = foldl (\b x -> joinBound b (directBound x)) boundEmpty xs
directBound t@(TCon _ []) =
  let b = rowBits t
  in if b == 0 then boundEmpty else BoundKnown b []
directBound _ = boundEmpty

boundTy :: Bound -> Ty
boundTy BoundTop = TCon "$Top" []
boundTy (BoundKnown n vs) = effectRow n (map TVar vs)

showMaskNames :: Int -> Str
showMaskNames mask = strJoin ", " (effectNamesInMask effectLabelNames mask)

prettyRowVarName :: Str -> Str
prettyRowVarName v =
  if strStartsWith "$ls" v then
    let i = strIndexOf '_' v
    in if i >= 0 then strDrop (i + 1) v else v
  else if strStartsWith "$localRow" v then "e"
  else v

showBoundDesc :: Bound -> Str
showBoundDesc BoundTop = "unrestricted IO"
showBoundDesc (BoundKnown bits vs) =
  showTy (effectRow bits (map (TVar . prettyRowVarName) vs))

stripRowMod :: Str -> Str
stripRowMod nm =
  if strStartsWith "FastPrelude." nm then strDrop 12 nm
  else if strStartsWith "Main." nm then strDrop 5 nm
  else nm

showRowDesc :: Ty -> Str
showRowDesc t =
  case rowAliasName t of
    Just nm -> strConcat [stripRowMod nm, " (", showBoundDesc (rowLower imEmpty t), ")"]
    Nothing -> showBoundDesc (rowLower imEmpty t)

emptyAssumpEnv :: AssumpEnv
emptyAssumpEnv = AssumpEnv smEmpty []

lookupRigid :: AssumpEnv -> Str -> RigidInfo
lookupRigid (AssumpEnv mp _) v =
  case smLookup v mp of
    Just info -> info
    Nothing -> RigidInfo 0 0 Nothing

intersectCap :: Maybe Int -> Maybe Int -> Maybe Int
intersectCap Nothing b = b
intersectCap a Nothing = a
intersectCap (Just a) (Just b) = Just (andI a b)

rigidEq :: RigidInfo -> RigidInfo -> Bool
rigidEq (RigidInfo r1 e1 c1) (RigidInfo r2 e2 c2) =
  r1 == r2 && e1 == e2 &&
  case (c1, c2) of
    (Nothing, Nothing) -> True
    (Just a, Just b) -> a == b
    _ -> False

updateRigid :: Str -> (RigidInfo -> RigidInfo) -> StrMap RigidInfo -> StrMap RigidInfo
updateRigid v f mp =
  let cur = case smLookup v mp of { Just info -> info; Nothing -> RigidInfo 0 0 Nothing }
  in smInsert v (f cur) mp

addAssumpPred :: Pred -> AssumpEnv -> Either Str AssumpEnv
addAssumpPred (IsIn "$Has" [lbl, r]) (AssumpEnv mp rels) =
  let bit = rowBits lbl
      lname = showRowMember lbl
  in case rowLower imEmpty r of
       BoundTop -> Right (AssumpEnv mp rels)
       BoundKnown rBits rVars ->
         if andI rBits bit /= 0 then Right (AssumpEnv mp rels)
         else if null rVars then
           Left (strConcat ["contradictory effect constraint: ", lname, " is not permitted by ", showRowDesc r])
         else case rVars of
                [v] -> Right (AssumpEnv (updateRigid v (\(RigidInfo req excl cap) -> RigidInfo (orI req bit) excl cap) mp) rels)
                _ -> Right (AssumpEnv mp (RelAssump bit [] rBits rVars : rels))
addAssumpPred (IsIn "$Lacks" [lbl, r]) (AssumpEnv mp rels) =
  let bit = rowBits lbl
      lname = showRowMember lbl
  in case rowLower imEmpty r of
       BoundTop ->
         Left (strConcat ["contradictory effect constraint: unrestricted IO cannot lack ", lname])
       BoundKnown rBits rVars ->
         if andI rBits bit /= 0 then
           Left (strConcat ["contradictory effect constraint: ", lname, " is excluded from ", showRowDesc r])
         else
           let mp1 = foldl (\m v -> updateRigid v (\(RigidInfo req excl cap) -> RigidInfo req (orI excl bit) cap) m) mp rVars
           in Right (AssumpEnv mp1 rels)
addAssumpPred (IsIn "$Subset" [r1, r2]) (AssumpEnv mp rels) =
  case (rowLower imEmpty r1, rowLower imEmpty r2) of
    (_, BoundTop) -> Right (AssumpEnv mp rels)
    (BoundTop, _) ->
      Left (strConcat ["contradictory effect constraint: unrestricted IO is not a subset of ", showRowDesc r2])
    (BoundKnown aBits aVars, BoundKnown bBits bVars) ->
      if null bVars then
        let miss = maskRemainder aBits bBits
        in if miss /= 0 then
             Left (strConcat ["contradictory effect constraint: ", showRowDesc r1,
                              " is not a subset of ", showRowDesc r2,
                              " (missing ", showMaskNames miss, ")"])
           else
             let mp1 = foldl (\m v -> updateRigid v (\(RigidInfo req excl cap) -> RigidInfo req excl (intersectCap cap (Just bBits))) m) mp aVars
             in Right (AssumpEnv mp1 rels)
      else
        let mp1 = case bVars of
                    [w] ->
                      let extra = maskRemainder aBits bBits
                      in if extra == 0 then mp
                         else updateRigid w (\(RigidInfo req excl cap) -> RigidInfo (orI req extra) excl cap) mp
                    _ -> mp
        in Right (AssumpEnv mp1 (RelAssump aBits aVars bBits bVars : rels))
addAssumpPred _ env = Right env

closeAssumps :: AssumpEnv -> Either Str AssumpEnv
closeAssumps (AssumpEnv mp0 rels) =
  let setIfChanged (changed, mp) v newInfo =
        let oldInfo = case smLookup v mp of { Just x -> x; Nothing -> RigidInfo 0 0 Nothing }
        in if rigidEq oldInfo newInfo then (changed, mp) else (True, smInsert v newInfo mp)
      tighten st (v, RigidInfo req excl mcap) =
        case mcap of
          Just cap ->
            let cap1 = maskRemainder cap excl
            in setIfChanged st v (RigidInfo req excl (Just cap1))
          Nothing -> st
      applyRel st@(changed, mp) (RelAssump aBits aVars cBits cVars) =
        let cur = AssumpEnv mp rels
            lhsReq = foldl (\m v -> let RigidInfo r _ _ = lookupRigid cur v in orI m r) aBits aVars
            st1 = case cVars of
                    [w] ->
                      let extra = maskRemainder lhsReq cBits
                          RigidInfo wr we wc = lookupRigid cur w
                      in if extra == 0 then st else setIfChanged st w (RigidInfo (orI wr extra) we wc)
                    _ -> st
            (_, mp1) = st1
            cur1 = AssumpEnv mp1 rels
            allCapped = not (null cVars) && all (\w -> case lookupRigid cur1 w of { RigidInfo _ _ (Just _) -> True; _ -> False }) cVars
        in if allCapped then
             let rhsCap = foldl (\m w -> case lookupRigid cur1 w of { RigidInfo _ _ (Just cw) -> orI m cw; _ -> m }) cBits cVars
             in foldl (\acc v ->
                         let RigidInfo vr ve vc = lookupRigid (AssumpEnv (snd acc) rels) v
                         in setIfChanged acc v (RigidInfo vr ve (intersectCap vc (Just rhsCap)))) st1 aVars
           else
             let exclOf w = case lookupRigid cur1 w of
                              RigidInfo _ ex Nothing -> ex
                              RigidInfo _ _ (Just cw) -> xorI (-1) cw
                 commonExcl = case cVars of
                                [] -> 0
                                (w:ws) -> foldl (\acc u -> andI acc (exclOf u)) (exclOf w) ws
                 rhsExcl = maskRemainder commonExcl cBits
             in if rhsExcl == 0 then st1
                else foldl (\acc v ->
                              let RigidInfo vr ve vc = lookupRigid (AssumpEnv (snd acc) rels) v
                              in setIfChanged acc v (RigidInfo vr (orI ve rhsExcl) vc)) st1 aVars
      loop mp =
        let st1 = foldl tighten (False, mp) (smToList mp)
            (changed, mp2) = foldl applyRel st1 rels
        in if changed then loop mp2 else mp2
      finalMp = loop mp0
      finalEnv = AssumpEnv finalMp rels
      checkRigid [] = Right ()
      checkRigid ((v, RigidInfo req excl mcap):rest) =
        let both = andI req excl
        in if both /= 0 then
             Left (strConcat ["contradictory effect constraints on row ", v, ": ",
                              showMaskNames both, " is both required and excluded"])
           else case mcap of
             Just cap ->
               let over = maskRemainder req cap
               in if over /= 0 then
                    Left (strConcat ["contradictory effect constraints on row ", v, ": ",
                                     showMaskNames over, " is required but disallowed by [",
                                     showMaskNames cap, "]"])
                  else checkRigid rest
             Nothing -> checkRigid rest
      checkRels [] = Right ()
      checkRels (RelAssump aBits aVars cBits cVars : rest) =
        let allCapped = all (\w -> case lookupRigid finalEnv w of { RigidInfo _ _ (Just _) -> True; _ -> False }) cVars
        in if not allCapped then checkRels rest
           else
             let lhsReq = foldl (\m v -> let RigidInfo r _ _ = lookupRigid finalEnv v in orI m r) aBits aVars
                 rhsCap = foldl (\m w -> case lookupRigid finalEnv w of { RigidInfo _ _ (Just cw) -> orI m cw; _ -> m }) cBits cVars
                 over = maskRemainder lhsReq rhsCap
             in if over /= 0 then
                  Left (strConcat ["contradictory effect constraints: ", showMaskNames over,
                                   " exceeds allowed subset [", showMaskNames rhsCap, "]"])
                else checkRels rest
  in case checkRigid (smToList finalMp) of
       Left err -> Left err
       Right () ->
         case checkRels rels of
           Left err -> Left err
           Right () -> Right finalEnv

extendAssumpEnvEither :: AssumpEnv -> [Pred] -> Either Str AssumpEnv
extendAssumpEnvEither env0 preds =
  let step (Left err) _ = Left err
      step (Right env) p = addAssumpPred p env
  in case foldl step (Right env0) preds of
       Left err -> Left err
       Right env1 -> closeAssumps env1

buildAssumpEnv :: [Pred] -> Either Str AssumpEnv
buildAssumpEnv = extendAssumpEnvEither emptyAssumpEnv

assumpConsistent :: [Pred] -> Bool
assumpConsistent preds =
  case buildAssumpEnv preds of
    Left _ -> False
    Right _ -> True

varCoveredBy :: AssumpEnv -> Str -> Int -> [Str] -> Int -> Bool
varCoveredBy env@(AssumpEnv _ rels) v0 bBits bVars rhsPermitted =
  let go visited v =
        if elemStr v bVars then True
        else if elemStr v visited then False
        else
          let RigidInfo _ _ mcap = lookupRigid env v
              byCap = case mcap of
                        Just cap -> maskRemainder cap rhsPermitted == 0
                        Nothing -> False
              visited1 = v : visited
              tryRel (RelAssump _ lhsVs rhsBits rhsVs) =
                elemStr v lhsVs &&
                maskRemainder rhsBits rhsPermitted == 0 &&
                not (null rhsVs) &&
                all (go visited1) rhsVs
          in byCap || any tryRel rels
  in go [] v0

missingBoundUnder :: AssumpEnv -> Bound -> Bound -> Bound
missingBoundUnder _ _ BoundTop = boundEmpty
missingBoundUnder _ BoundTop (BoundKnown _ _) = BoundTop
missingBoundUnder env (BoundKnown aBits aVars) (BoundKnown bBits bVars) =
  let aEffective = foldl (\m v -> let RigidInfo req _ _ = lookupRigid env v in orI m req) aBits aVars
      rhsPermitted = foldl (\m w -> let RigidInfo req _ _ = lookupRigid env w in orI m req) bBits bVars
      missBits = maskRemainder aEffective rhsPermitted
      missVars = filter (\v -> not (varCoveredBy env v bBits bVars rhsPermitted)) aVars
  in BoundKnown missBits missVars

missingBound :: Bound -> Bound -> Bound
missingBound = missingBoundUnder emptyAssumpEnv

entailsBound :: AssumpEnv -> Bound -> Bound -> Bool
entailsBound env left right = boundIsEmpty (missingBoundUnder env left right)

entailsLacks :: AssumpEnv -> Int -> Bound -> Bool
entailsLacks _ _ BoundTop = False
entailsLacks env bit (BoundKnown bits vs) =
  let varLacks v =
        let RigidInfo _ excl mcap = lookupRigid env v
        in andI excl bit /= 0 ||
           case mcap of
             Just cap -> andI cap bit == 0
             Nothing -> False
  in andI bits bit == 0 && all varLacks vs

-- Conservative closed upper bound from a scheme's Subset constraints for MIR auditing.
actionCapWithCtx :: [Pred] -> Ty -> ActionCap
actionCapWithCtx ctx ty =
  let (rowPreds, _) = splitRowPreds ctx
  in case actionMask ty of
       CapKnown mask -> CapKnown mask
       CapUnrestricted ->
         if null rowPreds then CapUnrestricted
         else case snd (tyArrows ty) of
                TCon "$Effect" [row, _] ->
                  case buildAssumpEnv rowPreds of
                    Left _ -> CapUnrestricted
                    Right env ->
                      case rowLower imEmpty row of
                        BoundTop -> CapUnrestricted
                        BoundKnown bits vs ->
                          let addVar Nothing _ = Nothing
                              addVar (Just acc) v =
                                case lookupRigid env v of
                                  RigidInfo _ _ (Just cap) -> Just (orI acc cap)
                                  _ -> Nothing
                          in case foldl addVar (Just bits) vs of
                               Just cap -> CapKnown cap
                               Nothing -> CapUnrestricted
                _ -> CapUnrestricted

-- =========================================================================
-- Fixed-Point Closure & Deterministic Bounded Witness Reconstruction
-- =========================================================================

closeRowsUnder :: AssumpEnv -> IntMap Bound -> [Inclusion] -> IntMap Bound
closeRowsUnder assumps seed constraints =
  let grow (changed, env) (Inclusion loc _ a b) =
        case freeMetasTy b of
          [] -> (changed, env)
          [k] ->
            let old = lookupLower env k
                need = missingBoundUnder assumps (rowLower env a) (rowLower env b)
                new = joinBound old need
            in if boundEq old new then (changed, env)
               else (True, imInsert k new env)
          _ -> dieLoc loc "ambiguous effect row inference"
      loop env =
        let (changed, env1) = foldl grow (False, env) constraints
        in if changed then loop env1 else env1
  in loop seed

closeRows :: IntMap Bound -> [Inclusion] -> IntMap Bound
closeRows = closeRowsUnder emptyAssumpEnv

stripLocalSuffix :: Str -> Str
stripLocalSuffix s =
  let i = strIndexOf '#' s
  in if i >= 0 then strTake i s else s

displayOpName :: Str -> Str -> Str
displayOpName curMod raw =
  let clean = stripLocalSuffix raw
  in if strStartsWith "FastPrelude." clean then strDrop 12 clean
     else if not (strNull curMod) && strStartsWith (strAppend curMod ".") clean
          then strDrop (strLen curMod + 1) clean
     else clean

isTransparentOp :: Str -> Bool
isTransparentOp name =
  strNull name || strStartsWith "$" name ||
  elemStr name ["FastPrelude.>>=", "FastPrelude.>>", "FastPrelude.return",
                "FastPrelude.pure", "FastPrelude.fmap", "FastPrelude.<$>",
                "FastPrelude.<*>", "FastPrelude.*>", "FastPrelude.<*",
                "FastPrelude.$", "FastPrelude.id", "FastPrelude.const",
                "FastPrelude.flip", "FastPrelude..", "FastPrelude.=<<"]

exprLabel :: RowEnv -> Exp -> Str
exprLabel env (Exp _ _ node) =
  case node of
    CGlobal g _ -> if isTransparentOp g then "" else g
    CVar x ->
      case lookupRowEnv x env of
        Just (_, Just (_, orig)) | not (strNull orig) -> orig
        _ -> x
    CLocalInst x _ ->
      case lookupRowEnv x env of
        Just (_, Just (_, orig)) | not (strNull orig) -> orig
        _ -> x
    CApp f args ->
      let headNm = exprLabel env f
      in if not (strNull headNm) then headNm
         else case f of
                Exp _ _ (CGlobal g _) | elemStr g ["FastPrelude.$", "FastPrelude.id"] ->
                  case args of { (a:_) -> exprLabel env a; _ -> "" }
                _ -> ""
    CAnn _ inner -> exprLabel env inner
    CAnnPoly _ _ _ inner -> exprLabel env inner
    CLam _ _ _ body -> exprLabel env body
    _ -> ""

lookupRowEnv :: Str -> RowEnv -> Maybe (Scheme, Maybe WitnessStep)
lookupRowEnv _ [] = Nothing
lookupRowEnv x ((k, sc, orig):rest) =
  if strEq x k then Just (sc, orig) else lookupRowEnv x rest

edgeStep :: EdgeReason -> Maybe WitnessStep
edgeStep (EdgePass loc src dst) =
  if not (isTransparentOp src) then Just (loc, src)
  else if not (isTransparentOp dst) then Just (loc, dst)
  else Nothing
edgeStep (EdgeDecl loc _ bodyOp) =
  if not (isTransparentOp bodyOp) then Just (loc, bodyOp) else Nothing
edgeStep (EdgeSubset loc callee _) =
  if not (isTransparentOp callee) then Just (loc, callee) else Nothing
edgeStep (EdgeHas loc callee _) =
  if not (isTransparentOp callee) then Just (loc, callee) else Nothing
edgeStep (EdgeAnn loc op) =
  if not (isTransparentOp op) then Just (loc, op) else Nothing
edgeStep (EdgeBranch loc op) =
  if not (isTransparentOp op) then Just (loc, op) else Nothing

edgeBridgeStep :: EdgeReason -> Maybe WitnessStep
edgeBridgeStep (EdgePass loc src dst) =
  if not (isTransparentOp src) && not (isTransparentOp dst) && not (strEq src dst)
  then Just (loc, dst)
  else Nothing
edgeBridgeStep _ = Nothing

boundHasTarget :: Bound -> MissTarget -> Bool
boundHasTarget BoundTop MissTop = True
boundHasTarget BoundTop (MissBit _ _) = True
boundHasTarget (BoundKnown bits _) (MissBit bit _) = andI bits bit /= 0
boundHasTarget (BoundKnown _ vs) (MissVar v) = elemStr v vs
boundHasTarget _ _ = False

-- Cold-path cross-function witness expansion. Only runs when a mismatch
-- is actually reported, inspecting declared user equations in tblFcns
-- without retaining extra provenance tables on passing compilations.
calleeProvidesTarget :: EffectSigs -> Tables -> Str -> MissTarget -> Bool
calleeProvidesTarget sigs tbl g target =
  let msc = case smLookup g sigs of { Just sc -> Just sc; Nothing -> lookupSig tbl g }
  in case msc of
       Nothing -> False
       Just (Scheme _ _ ty) ->
         case snd (tyArrows ty) of
           TCon "FastPrelude.IO" _ ->
             case target of { MissTop -> True; _ -> False }
           TCon "$Effect" [r, _] ->
             case target of
               MissTop -> hasTopTy r
               MissBit bit _ -> andI (rowBits r) bit /= 0
               MissVar _ -> False
           _ -> False

collectDeclCalls :: EffectSigs -> Tables -> MissTarget -> [Decl] -> [[WitnessStep]]
collectDeclCalls sigs tbl target eqns =
  let isMatch g = calleeProvidesTarget sigs tbl g target
      pushOp loc nm stack = if isTransparentOp nm then stack else (loc, nm) : stack
      fromExpr stack (EVar l q) =
        let g = showQName q
        in if isMatch g then [reverse ((l, g) : stack)] else []
      fromExpr stack (EApp _ f a) =
        let headOpt = case f of
                        EVar fl q -> Just (fl, showQName q)
                        _ -> Nothing
            stackA = case headOpt of
                       Just (fl, h) | not (isMatch h) -> pushOp fl h stack
                       _ -> stack
        in fromExpr stack f ++ fromExpr stackA a
      fromExpr stack (ETypeApp _ f _) = fromExpr stack f
      fromExpr stack (ELam _ _ b) = fromExpr stack b
      fromExpr stack (ELet _ ds b) = concatMap (fromDecl stack) ds ++ fromExpr stack b
      fromExpr stack (EIf _ c t e) = fromExpr stack c ++ fromExpr stack t ++ fromExpr stack e
      fromExpr stack (EMultiIf _ gs) = concatMap (fromGrhs stack) gs
      fromExpr stack (ECase _ sc alts) = fromExpr stack sc ++ concatMap (fromAlt stack) alts
      fromExpr stack (EDo _ ss) = concatMap (fromStmt stack) ss
      fromExpr stack (ETuple _ es) = concatMap (fromExpr stack) es
      fromExpr stack (EList _ es) = concatMap (fromExpr stack) es
      fromExpr stack (EListComp _ e ss) = fromExpr stack e ++ concatMap (fromStmt stack) ss
      fromExpr stack (EEnumFromTo _ a b) = fromExpr stack a ++ fromExpr stack b
      fromExpr stack (EEnumFromThenTo _ a b c) = fromExpr stack a ++ fromExpr stack b ++ fromExpr stack c
      fromExpr stack (EInfixChain _ _ a ops) =
        fromExpr stack a ++ concatMap (\(_, _, e) -> fromExpr stack e) ops
      fromExpr stack (ENeg _ e) = fromExpr stack e
      fromExpr stack (ESectL _ e _) = fromExpr stack e
      fromExpr stack (ESectR _ _ e) = fromExpr stack e
      fromExpr stack (ESig _ e _) = fromExpr stack e
      fromExpr stack (EParen _ e) = fromExpr stack e
      fromExpr stack (ERecCon _ _ fs _) = concatMap (\(_, _, e) -> fromExpr stack e) fs
      fromExpr stack (ERecUpd _ b fs) = fromExpr stack b ++ concatMap (\(_, _, e) -> fromExpr stack e) fs
      fromExpr _ _ = []
      fromStmt stack (SBind _ _ e) = fromExpr stack e
      fromStmt stack (SLet _ ds) = concatMap (fromDecl stack) ds
      fromStmt stack (SExpr _ e) = fromExpr stack e
      fromGrhs stack (GuardedRhs _ gs e) = concatMap (fromStmt stack) gs ++ fromExpr stack e
      fromAlt stack (Alt _ _ gs wh) = concatMap (fromGrhs stack) gs ++ concatMap (fromDecl stack) wh
      fromRhs stack (Rhs _ gs wh) = concatMap (fromGrhs stack) gs ++ concatMap (fromDecl stack) wh
      fromDecl stack (DEqn _ _ _ rhs) = fromRhs stack rhs
      fromDecl stack (DPatBind _ _ rhs) = fromRhs stack rhs
      fromDecl _ _ = []
  in concatMap (fromDecl []) eqns

expandDeclChain :: Str -> Tables -> EffectSigs -> Str -> MissTarget -> [WitnessStep] -> [WitnessStep]
expandDeclChain prefix tbl sigs rootFn target base =
  let expand _ 0 _ = []
      expand seen depth nm =
        if strNull nm || smMember nm seen || smMember nm (tblPrims tbl) then []
        else case smLookup nm (tblFcns tbl) of
               Nothing -> []
               Just (defLoc, eqns) ->
                 if installedSource prefix nm defLoc then []
                 else
                   let seen1 = smInsert nm () seen
                       cands = filter (\steps -> case steps of { [] -> False; _ -> not (smMember (snd (last steps)) seen1) })
                                      (collectDeclCalls sigs tbl target eqns)
                       score steps =
                         let tailNm = snd (last steps)
                             sub = expand seen1 (depth - 1) tailNm
                             full = steps ++ sub
                             leafNm = snd (last full)
                             isLeaf = smMember leafNm (tblPrims tbl) ||
                                      case smLookup leafNm (tblFcns tbl) of
                                        Nothing -> True
                                        Just (l, _) -> installedSource prefix leafNm l
                             pen = if isLeaf then 0 else 100
                         in (pen + length full, full)
                       choose best x =
                         let sx = score x
                         in if fst sx < fst best then sx else best
                   in case cands of
                        [] -> []
                        (c:cs) -> snd (foldl choose (score c) cs)
  in case base of
       [] -> []
       _ ->
         let seen1 = foldl (\m (_, nm) -> smInsert nm () m) (smInsert rootFn () smEmpty) (init base)
             (_, lastNm) = last base
         in base ++ expand seen1 8 lastNm

-- Shortest deterministic BFS from failing meta(s) back to the edge that
-- directly introduces the missing capability, opaque IO, or rigid tail.
bfsWitness :: Str -> Tables -> EffectSigs -> Str -> IntMap Bound -> [Inclusion] -> [Int] -> MissTarget -> [WitnessStep]
bfsWitness prefix tbl sigs rootFn env edges startMetas target =
  let seeds = filter (\m -> boundHasTarget (lookupLower env m) target) (nubInt startMetas)
      initSeen = foldl (\mp m -> imInsert m () mp) imEmpty seeds
      initQueue = map (\m -> (m, 0, [])) seeds
      addStep r acc =
        let acc1 = case edgeBridgeStep r of { Just st -> st : acc; Nothing -> acc }
        in case edgeStep r of { Just st -> st : acc1; Nothing -> acc1 }
      pickShortest chain cands =
        let score (Inclusion _ reason _ _) =
              let raw = reverse (addStep reason chain)
                  full = expandDeclChain prefix tbl sigs rootFn target raw
              in (length full, raw)
            choose best x =
              let sx = score x
              in if fst sx < fst best then sx else best
        in case cands of
             [] -> []
             (c:cs) -> snd (foldl choose (score c) cs)
      pop [] [] = Nothing
      pop [] back = pop (reverse back) []
      pop (x:xs) back = Just (x, xs, back)
      go seen front back best =
        case pop front back of
          Nothing -> best
          Just ((m, depth, chain), front1, back1) ->
            let matching = filter (\(Inclusion _ _ lhs rhs) ->
                                     elemInt m (freeMetasTy rhs) &&
                                     boundHasTarget (rowLower env lhs) target) edges
                direct = filter (\(Inclusion _ _ lhs _) -> boundHasTarget (directBound lhs) target) matching
            in if not (null direct) then
                 pickShortest chain direct
               else if depth >= 16 then
                 let best1 = if null best && not (null chain) then reverse chain else best
                 in go seen front1 back1 best1
               else
                 let enqueue (sAcc, bAcc) (Inclusion _ reason lhs _) =
                       let chain1 = addStep reason chain
                           nextMs = filter (\m2 -> boundHasTarget (lookupLower env m2) target &&
                                                   not (imMember m2 sAcc)) (freeMetasTy lhs)
                       in foldl (\(s2, b2) m2 -> (imInsert m2 () s2, (m2, depth + 1, chain1) : b2)) (sAcc, bAcc) nextMs
                     (seen1, back2) = foldl enqueue (seen, back1) matching
                     best1 = if null best && not (null chain) then reverse chain else best
                 in go seen1 front1 back2 best1
  in go initSeen initQueue [] []

formatWitness :: Str -> Str -> [WitnessStep] -> Str
formatWitness curMod fnName rawSteps =
  let collapse [] _ acc = reverse acc
      collapse ((l, nm):rs) seen acc =
        let disp = displayOpName curMod nm
        in if strNull disp || smMember disp seen then collapse rs seen acc
           else collapse rs (smInsert disp () seen) ((l, disp) : acc)
      fnDisp = displayOpName curMod fnName
      seen0 = if strNull fnDisp then smEmpty else smInsert fnDisp () smEmpty
      steps = collapse rawSteps seen0 []
      pathNames =
        let baseNames = map snd steps
        in if strNull fnDisp then baseNames else fnDisp : baseNames
      locParts = foldr (\(l, disp) acc ->
                          if isNoLoc l then acc
                          else strConcat [showLoc l, ": ", disp] : acc) [] steps
      originLine = if null locParts then ""
                   else strConcat ["\n  origin    ", strJoin " -> " locParts]
      pathLine = if length pathNames <= 1 then ""
                 else strConcat ["\n  path      ", strJoin " -> " pathNames]
  in strAppend originLine pathLine

pickTarget :: Bound -> Maybe MissTarget
pickTarget BoundTop = Just MissTop
pickTarget (BoundKnown bits vs) =
  case effectNamesInMask effectLabelNames bits of
    (nm:_) -> Just (MissBit (effectLabelBit nm) nm)
    [] -> case vs of
            (v:_) -> Just (MissVar v)
            [] -> Nothing

formatMissingBound :: Bound -> Str
formatMissingBound BoundTop = "unrestricted IO"
formatMissingBound (BoundKnown bits vs) =
  let lbls = effectNamesInMask effectLabelNames bits
      vparts = map (\v -> strAppend "row variable " (prettyRowVarName v)) vs
  in strJoin ", " (lbls ++ vparts)

formatTargetRow :: IntMap Bound -> Ty -> Str
formatTargetRow env t =
  case rowAliasName t of
    Just nm -> strConcat [stripRowMod nm, " (", showBoundDesc (rowLower env t), ")"]
    Nothing -> showBoundDesc (rowLower env t)

solveRowsDetailed :: Str -> Tables -> EffectSigs -> Str -> SLoc -> AssumpEnv -> [Inclusion] -> [LacksGoal] -> IntMap Bound
solveRowsDetailed prefix tbl sigs fnName declLoc assumps constraints lacksGoals =
  let curMod = case qnameMod (splitCanonQName fnName) of { Just m -> m; Nothing -> "" }
      fnDisp = displayOpName curMod fnName
      header = if strNull fnDisp then "effect mismatch" else strAppend "effect mismatch in " fnDisp
      bounds = closeRowsUnder assumps imEmpty constraints
      witnessFor failReason srcTy target =
        let directSteps =
              if boundHasTarget (directBound srcTy) target then
                case edgeStep failReason of { Just st -> [st]; Nothing -> [] }
              else []
            metaSteps =
              if not (null directSteps) then directSteps
              else
                let found = bfsWitness prefix tbl sigs fnName bounds constraints (freeMetasTy srcTy) target
                in case edgeStep failReason of
                     Just st -> if null found then [st] else st : found
                     Nothing -> found
        in expandDeclChain prefix tbl sigs fnName target metaSteps
      validateInc _ (Inclusion loc reason a b) =
        let left = rowLower bounds a
            right = rowLower bounds b
            miss = missingBoundUnder assumps left right
        in if boundIsEmpty miss then ()
           else
             let errLoc = if not (isNoLoc declLoc) && (case reason of { EdgeDecl _ _ _ -> True; _ -> False })
                          then declLoc else loc
                 target = case pickTarget miss of { Just t -> t; Nothing -> MissTop }
                 witness = witnessFor reason a target
                 declNote = case reason of
                              EdgeDecl dl _ _ | not (isNoLoc dl) -> strConcat [" (", showLoc dl, ")"]
                              EdgeSubset sl _ _ | not (isNoLoc sl) -> strConcat [" (", showLoc sl, ")"]
                              _ -> ""
                 constrLine = case reason of
                                EdgeSubset _ _ (Just pol) ->
                                  strConcat ["\n  constraint Subset ", showBoundDesc left, " ", stripRowMod pol]
                                EdgeSubset _ _ Nothing ->
                                  strConcat ["\n  constraint Subset ", showBoundDesc left, " ", formatTargetRow bounds b]
                                EdgeHas _ _ lbl ->
                                  strConcat ["\n  constraint Has ", lbl, " ", formatTargetRow bounds b]
                                _ -> ""
                 msg = strConcat
                         [ header
                         , constrLine
                         , "\n  declared  ", formatTargetRow bounds b, declNote
                         , "\n  required  ", showBoundDesc left
                         , "\n  missing   ", formatMissingBound miss
                         , formatWitness curMod fnName witness
                         ]
             in dieLoc errLoc msg
      validateLack _ (LacksGoal loc bit lbl targetRow callee) =
        let actual = rowLower bounds targetRow
        in if entailsLacks assumps bit actual then ()
           else
             let target = case actual of
                            BoundTop -> MissTop
                            BoundKnown bits vs ->
                              if andI bits bit /= 0 then MissBit bit lbl
                              else case filter (\v -> not (entailsLacks assumps bit (BoundKnown 0 [v]))) vs of
                                     (v:_) -> MissVar v
                                     [] -> MissBit bit lbl
                 reason = EdgePass loc "" callee
                 witness = witnessFor reason targetRow target
                 forbidDesc = case target of
                                MissTop -> strConcat [lbl, " (unrestricted IO)"]
                                MissVar v -> strConcat [lbl, " (unresolved row variable ", prettyRowVarName v, ")"]
                                MissBit _ _ -> lbl
                 msg = strConcat
                         [ header
                         , "\n  constraint Lacks ", lbl, " ", showBoundDesc actual
                         , "\n  required  ", showBoundDesc actual
                         , "\n  forbidden ", forbidDesc
                         , formatWitness curMod fnName witness
                         ]
             in dieLoc loc msg
      _ = foldl validateInc () constraints
      _ = foldl validateLack () lacksGoals
  in bounds

solveRows :: [Inclusion] -> IntMap Bound
solveRows constraints =
  let emptyTbl = Tables emptyTypeEnv smEmpty smEmpty smEmpty smEmpty smEmpty emptyClassEnv smEmpty smEmpty []
  in solveRowsDetailed "" emptyTbl smEmpty "" noLoc emptyAssumpEnv constraints []

-- =========================================================================
-- Shape Generation, Instantiation, Generalization and Core Checking
-- =========================================================================

-- Every HM occurrence of a monad constructor gets a row. Instantiating
-- a quantified m once (including in (>>=), mapM and liftA2) shares the
-- *same* row at all occurrences of m, so a continuation contributes too.
freshShape :: Bool -> Bool -> Ty -> RowState -> (Ty, RowState)
freshShape infer negative t st =
  if not (hasAction t) then (t, st)
  else case t of
    TCon "FastPrelude.IO" args ->
      let RowState n cs ls ae = st
          r = if infer && negative then TVar (strAppend "$row" (showInt n)) else TMeta n
          (as, st1) = freshShapes infer negative args (RowState (n+1) cs ls ae)
      in (TCon "$Effect" (r:as), st1)
    TCon c ts ->
      let (xs, st1) = freshShapes infer negative ts st
      in (TCon c xs, st1)
    TFun a b ->
      let (x, st1) = freshShape infer (not negative) a st
          (y, st2) = freshShape infer negative b st1
      in (TFun x y, st2)
    TApp a b ->
      let (x, st1) = freshShape infer negative a st
          (y, st2) = freshShape infer negative b st1
      in (mkTApp x y, st2)
    _ -> (t, st)

freshShapes :: Bool -> Bool -> [Ty] -> RowState -> ([Ty], RowState)
freshShapes _ _ [] st = ([], st)
freshShapes infer neg (t:ts) st =
  let (x, st1) = freshShape infer neg t st
      (xs, st2) = freshShapes infer neg ts st1
  in (x:xs, st2)

instantiateRows :: SLoc -> Str -> Scheme -> [Ty] -> RowState -> (Ty, RowState)
instantiateRows loc callee sc@(Scheme vs ctx ty) ts st =
  let rows = schemeRowVariables sc
      bind (acc, RowState n cs ls ae) v = ((v, TMeta n):acc, RowState (n+1) cs ls ae)
      (rowSub, st1) = foldl bind ([], st) (filter (\v -> elemStr v vs) rows)
      shapes = if null rows || length ts /= length vs then ts
               else map snd (filter (\(v,_) -> not (elemStr v rows)) (zip vs ts))
      vars = if null rows then vs else filter (\v -> not (elemStr v rows)) vs
      -- A user-defined class (including MonadIO) can supply an arbitrary
      -- IO-producing method. Only the sealed Prelude instances preserve
      -- the row of the actions they combine.
      (rowPreds, classPreds) = splitRowPreds ctx
      opaque (IsIn cls types) =
        if elemStr cls ["FastPrelude.Monad", "FastPrelude.Applicative",
                        "FastPrelude.Functor", "FastPrelude.MonadFail"]
        then [] else concatMap freeTyVarsTy types
      blocked = concatMap opaque classPreds
      adapt (acc, s) (v,t) =
        if elemStr v blocked then ((v,t):acc, s)
        else let (a,s1) = freshShape False False t s in ((v,a):acc, s1)
      (args, RowState n2 cs2 ls2 ae2) = foldl adapt ([], st1) (zip vars shapes)
      fullSub = rowSub ++ args
      emitPred (csAcc, lsAcc) (IsIn "$Subset" [r1, r2]) =
        let r1' = substTy fullSub r1
            r2' = substTy fullSub r2
            pol = rowAliasName r2'
        in (Inclusion loc (EdgeSubset loc callee pol) r1' r2' : csAcc, lsAcc)
      emitPred (csAcc, lsAcc) (IsIn "$Has" [lbl, r]) =
        let r' = substTy fullSub r
            lname = showRowMember lbl
        in (Inclusion loc (EdgeHas loc callee lname) lbl r' : csAcc, lsAcc)
      emitPred (csAcc, lsAcc) (IsIn "$Lacks" [lbl, r]) =
        let r' = substTy fullSub r
            bit = rowBits lbl
            lname = showRowMember lbl
        in (csAcc, LacksGoal loc bit lname r' callee : lsAcc)
      emitPred acc _ = acc
      (cs3, ls3) = foldl emitPred (cs2, ls2) rowPreds
  in (substTy fullSub ty, RowState n2 cs3 ls3 ae2)

-- Generalize a local lambda once, without duplicating its constraint
-- graph at every application. Prove the summary with fresh rigid inputs.
-- A reference to a row outside the lambda keeps the binding monomorphic:
-- reads and writes of captured mutable state must still share a row.
localRows :: Scheme -> Exp -> RowState -> RowState -> Scheme
localRows sc@(Scheme vs ctx t) (Exp _ _ (CLam _ _ _ _)) (RowState lo before beforeL _) (RowState hi after afterL assumps) =
  let inputs = nubInt (concatMap freeMetasTy (fst (tyArrows t)))
      outer ty = any (\k -> k < lo || k >= hi) (freeMetasTy ty)
      capturedInc (Inclusion _ _ a b) = outer a || outer b
      capturedLack (LacksGoal _ _ _ r _) = outer r
      name k = strAppend "$localRow" (showInt k)
      add env k = imInsert k (BoundKnown 0 [name k]) env
      edges = take (length after - length before) after
      lacks = take (length afterL - length beforeL) afterL
  in if lo == hi || null inputs || outer t || any capturedInc edges || any capturedLack lacks then sc
     else
       let seed = foldl add imEmpty inputs
           prelim = closeRowsUnder assumps seed edges
           validWith ae (Inclusion _ _ a b) =
             entailsBound ae (rowLower prelim a) (rowLower prelim b)
           validLackWith ae (LacksGoal _ bit _ r _) =
             entailsLacks ae bit (rowLower prelim r)
       in if all (validWith assumps) edges && all (validLackWith assumps) lacks then
            Scheme (vs ++ map name inputs) ctx (freezeRows prelim t)
          else
            -- Try inferring Subset/Lacks predicates for local input rows
            -- that flow into the lambda's result row.
            let resVars = freeTyVarsTy (freezeRows prelim (snd (tyArrows t)))
                collectCap mp (Inclusion _ _ a b) =
                  case (rowLower prelim a, rowLower prelim b) of
                    (BoundKnown _ needs, BoundKnown bits []) ->
                      foldl (\acc v ->
                               if not (elemStr v resVars) || not (strStartsWith "$localRow" v) then acc
                               else let cap = case smLookup v acc of { Just (old, _) -> (andI old bits, Nothing); Nothing -> (bits, rowAliasName b) }
                                    in smInsert v cap acc) mp needs
                    _ -> mp
                caps = foldl collectCap smEmpty edges
                collectExcl mp (LacksGoal _ bit _ r _) =
                  case rowLower prelim r of
                    BoundKnown _ needs ->
                      foldl (\acc v ->
                               if not (strStartsWith "$localRow" v) then acc
                               else let old = case smLookup v acc of { Just x -> x; Nothing -> 0 }
                                    in smInsert v (orI old bit) acc) mp needs
                    BoundTop -> mp
                excls = foldl collectExcl smEmpty lacks
                capPreds = map (\(v, (bits, mpol)) ->
                                  let rhs = case mpol of
                                              Just p -> TCon "$NamedRow" [TCon p [], effectRow bits []]
                                              Nothing -> effectRow bits []
                                  in IsIn "$Subset" [TVar v, rhs]) (smToList caps)
                lackPreds = concatMap (\(v, bits) ->
                                         let covered = case smLookup v caps of { Just (c, _) -> maskRemainder bits c; Nothing -> bits }
                                         in map (\lbl -> IsIn "$Lacks" [TCon (strAppend "$" lbl) [], TVar v])
                                                (effectNamesInMask effectLabelNames covered)) (smToList excls)
                inferred = capPreds ++ lackPreds
            in if null inferred then sc
               else case extendAssumpEnvEither assumps inferred of
                      Left _ -> sc
                      Right ae1 ->
                        let env1 = closeRowsUnder ae1 seed edges
                            okE (Inclusion _ _ a b) = entailsBound ae1 (rowLower env1 a) (rowLower env1 b)
                            okL (LacksGoal _ bit _ r _) = entailsLacks ae1 bit (rowLower env1 r)
                        in if all okE edges && all okL lacks
                           then Scheme (vs ++ map name inputs) (ctx ++ inferred) (freezeRows env1 t)
                           else sc
localRows sc _ _ _ = sc

-- Contravariant function arguments, covariant action results. Ordinary
-- data parameters are invariant: a Ref may be both read and written.
requireFlow :: SLoc -> EdgeReason -> Ty -> Ty -> RowState -> RowState
requireFlow loc reason src dst st =
  let action r as s bs (RowState n cs ls ae) =
        let st1 = if tyEq r s || tyEq s (TCon "$Top" []) then RowState n cs ls ae
                  else RowState n (Inclusion loc reason r s : cs) ls ae
        in foldl (\z (a,b) -> requireFlow loc reason a b z) st1 (zip as bs)
      invariant z (a,b) = requireFlow loc reason b a (requireFlow loc reason a b z)
      top = TCon "$Top" []
  in if not (hasAction src || hasAction dst) then st
     else case (src, dst) of
       (TFun a b, TFun x y) -> requireFlow loc reason b y (requireFlow loc reason x a st)
       (TCon "$Effect" (r:as), TCon "$Effect" (s:bs)) -> action r as s bs st
       (TCon "FastPrelude.IO" as, TCon "$Effect" (s:bs)) -> action top as s bs st
       (TCon "$Effect" (r:as), TCon "FastPrelude.IO" bs) -> action r as top bs st
       (TCon "FastPrelude.IO" as, TCon "FastPrelude.IO" bs) -> action top as top bs st
       (TCon c as, TCon d bs) | strEq c d && length as == length bs ->
         foldl invariant st (zip as bs)
       (TApp a b, TApp x y) -> invariant (invariant st (a,x)) (b,y)
       _ -> dieLoc loc (strConcat ["inconsistent effect shapes: ", showTy src, " vs ", showTy dst])

freezeRows :: IntMap Bound -> Ty -> Ty
freezeRows env t =
  case t of
    TCon "$Effect" (r:args) ->
      let as = map (freezeRows env) args
      in case rowLower env r of
           BoundTop -> TCon "FastPrelude.IO" as
           b -> TCon "$Effect" (boundTy b:as)
    TCon c ts -> TCon c (map (freezeRows env) ts)
    TFun a b -> TFun (freezeRows env a) (freezeRows env b)
    TApp a b -> mkTApp (freezeRows env a) (freezeRows env b)
    _ -> t

hasWorld :: Ty -> Bool
hasWorld (TCon c ts) = strEq c tyConWorld || any hasWorld ts
hasWorld (TFun a b) = hasWorld a || hasWorld b
hasWorld (TApp a b) = hasWorld a || hasWorld b
hasWorld _ = False

-- Analyze typed Core before any specialization, dead code elimination or
-- fusion. The World constructor and the IO destructor are not user-level
-- ways to manufacture a pure value. Raw operations can only run under IO.
checkAction :: Tables -> EffectSigs -> RowEnv -> Bool -> Exp -> RowState -> (Ty, RowState)
checkAction tbl sigs env inside (Exp ty loc node) st =
  let go = checkAction tbl sigs env inside
      localEntry x = case lookupRowEnv x env of
                       Just entry -> entry
                       Nothing -> dieLoc loc (strAppend "unbound effect local " x)
      visit s arg = snd (go arg s)
      branch result s b =
        let (bt, s1) = go b s
        in requireFlow (eLoc b) (EdgeBranch (eLoc b) (exprLabel env b)) bt result s1
      extend (x, t) = (x, Scheme [] [] t, Nothing)
      context (Exp _ _ (CAnnPoly _ ps _ rhs)) = (ps, rhs)
      context e = ([], e)
      addLocalAssumps sloc ctx (RowState n cs ls ae) =
        let (rpreds, _) = splitRowPreds ctx
        in if null rpreds then RowState n cs ls ae
           else case extendAssumpEnvEither ae rpreds of
                  Left err -> dieLoc sloc err
                  Right ae1 -> RowState n cs ls ae1
      checkRec defs body =
        let prep (bs, s) (x, vs, e) =
              let (ctx, rhs) = context e
                  s0 = addLocalAssumps (eLoc e) ctx s
                  (t, s1) = case rhs of
                              Exp _ _ (CAnn ann _) -> (ann, s0)
                              _ -> freshShape False False (eTy rhs) s0
              in ((x, Scheme vs ctx t, Nothing):bs, s1)
            (bindings, s0) = foldl prep ([], st) defs
            envRec = bindings ++ env
            rec = checkAction tbl sigs envRec inside
            step s ((x, Scheme _ _ dst, _), (_, _, rhs)) =
              let (_, inner) = context rhs
                  (actual, s1) = rec inner s
              in requireFlow (eLoc inner) (EdgeDecl (eLoc inner) x (exprLabel envRec inner)) actual dst s1
            s2 = foldl step s0 (zip (reverse bindings) defs)
        in rec body s2
  in case node of
    CVar x ->
      if not inside && hasWorld ty then dieLoc loc "World escapes its IO scope"
      else case fst (localEntry x) of
             Scheme [] [] t -> (t, st)
             sc -> instantiateRows loc x sc [] st
    CLocalInst x ts ->
      if (not inside && hasWorld ty) || any hasWorld ts then dieLoc loc "World escapes its IO scope"
      else let (sc@(Scheme _ ctx _), _) = localEntry x
           in if hasAction ty || any isRowPred ctx then instantiateRows loc x sc ts st else (ty, st)
    CGlobal g ts ->
      if hasWorld ty && (not inside || any hasWorld ts ||
          not (smMember g (tblPrims tbl) || strEq g "FastPrelude.unIO")) then
        dieLoc loc (strAppend "raw World operation outside an IO constructor: " g)
      else if not (hasAction ty) then
        case smLookup g sigs of
          Just sc@(Scheme _ ctx _) | any isRowPred ctx -> instantiateRows loc g sc ts st
          _ -> (ty, st)
      else case smLookup g sigs of
             Just sc -> instantiateRows loc g sc ts st
             Nothing ->
               case lookupSig tbl g of
                 Just sc -> instantiateRows loc g sc ts st
                 Nothing -> dieLoc loc (strAppend "missing effect signature " g)
    CCon c ts ->
      if strEq c "FastPrelude.World" then dieLoc loc "World cannot be constructed in user code"
      else if any hasWorld ts || (not (strEq c "FastPrelude.IO") && hasWorld ty)
           then dieLoc loc "World escapes its IO scope"
      else if not (hasAction ty) then (ty, st)
      else case lookupConInfo tbl c of
        Just ci ->
          let (args, s1) = freshShapes False False ts st
          in (constructorType (tblTypeEnv tbl) ci args, s1)
        Nothing -> dieLoc loc (strAppend "unknown effect constructor " c)
    CAnn ann inner ->
      let (actual, s1) = go inner st
      in (ann, requireFlow loc (EdgeAnn loc (exprLabel env inner)) actual ann s1)
    CAnnPoly _ ctx _ inner ->
      let s0 = addLocalAssumps loc ctx st
      in checkAction tbl sigs env inside inner s0
    CApp f args ->
      let (fn, s1) = go f st
          -- Passing the token to a polymorphic helper could close over it
          -- in a pure function. Only a direct World worker consumes it.
          _ = if inside && any (\e -> hasWorld (eTy e)) args then
                case f of
                  Exp _ _ (CCon "FastPrelude.IO" _) -> ()
                  Exp _ _ (CGlobal _ _) -> ()
                  _ -> if tyEq (eTy (last args)) tyWorld && not (any (\e -> hasWorld (eTy e)) (init args)) && not (isFunTy ty)
                       then () else dieLoc loc "World cannot be captured in a pure callback"
              else ()
          raw = case f of
                  Exp _ _ (CCon "FastPrelude.IO" _) -> True
                  _ -> inside
          apply callee (TFun arg res, s) e =
            let (actual, s2) = checkAction tbl sigs env raw e s
                srcOp = exprLabel env e
            in (res, requireFlow (eLoc e) (EdgePass (eLoc e) srcOp callee) actual arg s2)
          apply _ (bad, _) _ = dieLoc loc (strAppend "non-function in effect inference: " (showTy bad))
      in if hasAction fn then foldl (apply (exprLabel env f)) (fn, s1) args else (ty, foldl visit s1 args)
    CLam _ _ params body ->
      let _ = if any (\(_,t) -> hasWorld t && not (tyEq t tyWorld)) params
              then dieLoc loc "World cannot be a higher-order parameter" else ()
          (ps, s1) = freshShapes False False (map snd params) st
          env1 = map extend (zip (map fst params) ps) ++ env
          inWorld = inside && not (null ps) && tyEq (last ps) tyWorld
          (b, s2) = checkAction tbl sigs env1 inWorld body s1
      in (mkTFun ps b, s2)
    CLet x rhs body ->
      let (t, s1) = go rhs st
          sc = localRows (Scheme [] [] t) rhs st s1
          orig = if hasAction t then let lbl = exprLabel env rhs in if strNull lbl then Nothing else Just (eLoc rhs, lbl) else Nothing
      in checkAction tbl sigs ((x, sc, orig):env) inside body s1
    CLetPoly _ x vs rhs body ->
      let (ctx, e) = context rhs
          s0 = addLocalAssumps (eLoc rhs) ctx st
          (t, s1) = checkAction tbl sigs env inside e s0
          sc = case e of
                 Exp _ _ (CAnn ann _) -> Scheme vs ctx ann
                 _ -> localRows (Scheme vs ctx t) e s0 s1
          orig = if hasAction t then let lbl = exprLabel env e in if strNull lbl then Nothing else Just (eLoc e, lbl) else Nothing
      in checkAction tbl sigs ((x, sc, orig):env) inside body s1
    CLetRec _ defs body -> checkRec (map (\(x,e) -> (x,[],e)) defs) body
    CLetRecPoly _ defs body -> checkRec defs body
    CIf cond yes no ->
      let (res, s1) = freshShape False False ty (visit st cond)
      in (res, branch res (branch res s1 yes) no)
    CCase scrut x alts def ->
      let (scr, s1) = go scrut st
          (res, s2) = freshShape False False ty s1
          alt s (c, fields, b) =
            if strEq c "FastPrelude.IO" then dieLoc loc "IO actions cannot be deconstructed in user code"
            else
              let fieldTypes = case (lookupConInfo tbl c, scr) of
                    (Just ci, TCon _ ts) -> map (substTy (zip (ciTyVars ci) ts)) (ciFields ci)
                    _ -> map snd fields
                  env1 = map extend (zip (map fst fields) fieldTypes) ++ (extend (x, scr):env)
                  (actual, s3) = checkAction tbl sigs env1 inside b s
              in requireFlow (eLoc b) (EdgeBranch (eLoc b) (exprLabel env1 b)) actual res s3
          s4 = foldl alt s2 alts
      in (res, case def of { Just d -> branch res s4 d; Nothing -> s4 })
    CTrap _ -> freshShape False False ty st
    _ -> (ty, st)

-- Only inferred inputs may be restricted by a closed callee contract.
-- Provisional inputs that flow into the result or carry Lacks constraints
-- generalize with row predicates instead of losing row polymorphism.
restrictInputs :: AssumpEnv -> [Str] -> [Inclusion] -> [LacksGoal] -> ([(Str, Ty)], [Pred])
restrictInputs assumps resultVars edges lacks =
  let preliminary = closeRowsUnder assumps imEmpty edges
      collectCap m (Inclusion _ _ a b) =
        case (rowLower preliminary a, rowLower preliminary b) of
          (BoundKnown _ needs, BoundKnown bits []) ->
            let narrow acc v =
                  if not (strStartsWith "$row" v) then acc
                  else let cap = case smLookup v acc of
                                   Just (old, _) -> (andI old bits, Nothing)
                                   Nothing -> (bits, rowAliasName b)
                       in smInsert v cap acc
            in foldl narrow m needs
          _ -> m
      caps = foldl collectCap smEmpty edges
      collectExcl m (LacksGoal _ bit _ r _) =
        case rowLower preliminary r of
          BoundKnown _ needs ->
            foldl (\acc v ->
                     if not (strStartsWith "$row" v) then acc
                     else let old = case smLookup v acc of { Just x -> x; Nothing -> 0 }
                          in smInsert v (orI old bit) acc) m needs
          BoundTop -> m
      excls = foldl collectExcl smEmpty lacks
      allVars = nubStr (map fst (smToList caps) ++ map fst (smToList excls))
      classify (subs, preds) v =
        let mcap = smLookup v caps
            excl = case smLookup v excls of { Just x -> x; Nothing -> 0 }
        in if excl /= 0 || elemStr v resultVars then
             let subP = case mcap of
                          Just (bits, Just pol) -> [IsIn "$Subset" [TVar v, TCon "$NamedRow" [TCon pol [], effectRow bits []]]]
                          Just (bits, Nothing) -> [IsIn "$Subset" [TVar v, effectRow bits []]]
                          Nothing -> []
                 extraExcl = case mcap of { Just (bits, _) -> maskRemainder excl bits; Nothing -> excl }
                 lackP = map (\lbl -> IsIn "$Lacks" [TCon (strAppend "$" lbl) [], TVar v])
                             (effectNamesInMask effectLabelNames extraExcl)
             in (subs, preds ++ subP ++ lackP)
           else
             case mcap of
               Just (bits, _) -> ((v, effectRow bits []) : subs, preds)
               Nothing -> (subs, preds)
  in foldl classify ([], []) allVars

-- Read-only pre-scan: pure definitions that mention no Action, World,
-- annotation or effect-tracked global cannot violate row or World rules.
expNeedsEffectCheck :: EffectSigs -> Exp -> Bool
expNeedsEffectCheck sigs (Exp ty _ node) =
  hasAction ty || hasWorld ty ||
  case node of
    CGlobal g ts -> smMember g sigs || any hasWorld ts
    CCon c ts -> strEq c "FastPrelude.World" || strEq c "FastPrelude.IO" || any hasWorld ts
    CLocalInst _ ts -> any hasWorld ts
    CApp f args -> expNeedsEffectCheck sigs f || any (expNeedsEffectCheck sigs) args
    CLam _ _ ps b -> any (\(_, t) -> hasAction t || hasWorld t) ps || expNeedsEffectCheck sigs b
    CLet _ r b -> expNeedsEffectCheck sigs r || expNeedsEffectCheck sigs b
    CLetPoly _ _ _ r b -> expNeedsEffectCheck sigs r || expNeedsEffectCheck sigs b
    CLetRec _ bs b -> any (\(_, e) -> expNeedsEffectCheck sigs e) bs || expNeedsEffectCheck sigs b
    CLetRecPoly _ bs b -> any (\(_, _, e) -> expNeedsEffectCheck sigs e) bs || expNeedsEffectCheck sigs b
    CIf c t e -> expNeedsEffectCheck sigs c || expNeedsEffectCheck sigs t || expNeedsEffectCheck sigs e
    CCase sc _ alts md ->
      expNeedsEffectCheck sigs sc ||
      any (\(c, fs, b) -> strEq c "FastPrelude.IO" || any (\(_, ft) -> hasAction ft || hasWorld ft) fs || expNeedsEffectCheck sigs b) alts ||
      case md of { Just d -> expNeedsEffectCheck sigs d; Nothing -> False }
    CAnn t e -> hasAction t || hasWorld t || expNeedsEffectCheck sigs e
    CAnnPoly _ ctx t e -> any isRowPred ctx || hasAction t || hasWorld t || expNeedsEffectCheck sigs e
    _ -> False

-- Unsigned functions in one SCC share provisional rows, including
-- back-edges. Signed functions are checked independently under their own
-- rigid row assumptions so two signed definitions never conflate row names.
checkActionGroup :: Str -> Tables -> EffectSigs -> [(Str, Scheme, Exp)] -> EffectSigs
checkActionGroup prefix tbl sigs defs =
  let isSigned (g, _, _) = smMember g sigs
      unsignedDefs = filter (\d@(g, Scheme _ _ ty, body) ->
                               not (isSigned d) && (hasAction ty || expNeedsEffectCheck sigs body)) defs
      signedDefs = filter isSigned defs
      defLocOf g body = case smLookup g (tblFcns tbl) of { Just (l, _) -> l; Nothing -> eLoc body }
      sigs1 =
        if null unsignedDefs then sigs
        else
          let prepare (rows, s) (g, Scheme vs ctx ty, _) =
                if not (hasAction ty) then (rows, s)
                else let (shape, s1) = freshShape True False ty s
                     in (smInsert g (Scheme vs ctx shape) rows, s1)
              (pending, start) = foldl prepare (sigs, RowState 0 [] [] emptyAssumpEnv) unsignedDefs
              check (s, actuals) (g, Scheme _ _ ty, body) =
                let dst = case smLookup g pending of
                            Just (Scheme _ _ t) -> t
                            Nothing -> ty
                    (actual, s1) = checkAction tbl pending [] False body s
                    dl = defLocOf g body
                    s2 = if hasAction actual || hasAction dst
                         then requireFlow (eLoc body) (EdgeDecl dl g (exprLabel [] body)) actual dst s1
                         else s1
                in (s2, (g, dl, actual) : actuals)
              RowState n _ _ _ = start
              (RowState _ cs ls localAe, revActuals) = foldl check (start, []) unsignedDefs
              edges = reverse cs
              lacks = reverse ls
              prelim = if null edges then imEmpty else closeRowsUnder localAe imEmpty edges
              resVars = if n == 0 then []
                        else nubStr (concatMap (\(_, _, actual) ->
                                                  freeTyVarsTy (freezeRows prelim (snd (tyArrows actual)))) revActuals)
              (sub, infPreds) = if n == 0 then ([], []) else restrictInputs localAe resVars edges lacks
              applyInc (Inclusion loc r a b) = Inclusion loc r (substTy sub a) (substTy sub b)
              applyLack (LacksGoal loc bit lbl r cal) = LacksGoal loc bit lbl (substTy sub r) cal
              edges1 = if null sub then edges else map applyInc edges
              lacks1 = if null sub then lacks else map applyLack lacks
              ae1 = case extendAssumpEnvEither localAe infPreds of
                      Left err -> die err
                      Right x -> x
              firstFn = case unsignedDefs of { ((g, _, _):_) -> g; [] -> "" }
              firstLoc = case unsignedDefs of { ((g, _, b):_) -> defLocOf g b; [] -> noLoc }
              bounds = if null edges1 && null lacks1 then imEmpty
                       else solveRowsDetailed prefix tbl pending firstFn firstLoc ae1 edges1 lacks1
              store rows (g, _, _) =
                case smLookup g pending of
                  Just (Scheme vs ctx t) ->
                    let ty = freezeRows bounds (substTy sub t)
                        fvs = freeTyVarsTy ty
                        keepP p = all (\v -> elemStr v fvs) (freeTyVarsPred p)
                        pctx = ctx ++ filter keepP infPreds
                        sc = Scheme (nubStr (vs ++ rowVariables ty ++ concatMap freeTyVarsPred pctx)) pctx ty
                    in smInsert g sc rows
                  Nothing -> rows
          in foldl store sigs (reverse revActuals)
      checkSigned _ (g, _, body) =
        case smLookup g sigs1 of
          Nothing -> ()
          Just (Scheme _ ctx dst) ->
            let dl = defLocOf g body
                (rowPreds, _) = splitRowPreds ctx
                ae0 = case buildAssumpEnv rowPreds of
                        Left err -> dieLoc dl err
                        Right x -> x
                (actual, s1) = checkAction tbl sigs1 [] False body (RowState 0 [] [] ae0)
                RowState _ cs ls ae1 = requireFlow (eLoc body) (EdgeDecl dl g (exprLabel [] body)) actual dst s1
                edges = reverse cs
                lacks = reverse ls
                _ = if null edges && null lacks then imEmpty
                    else solveRowsDetailed prefix tbl sigs1 g dl ae1 edges lacks
            in ()
      _ = foldl checkSigned () signedDefs
  in sigs1

checkContract :: SLoc -> Ty -> Ty -> ()
checkContract loc actual declared =
  let RowState _ cs ls ae = requireFlow loc (EdgeAnn loc "") actual declared (RowState 0 [] [] emptyAssumpEnv)
      emptyTbl = Tables emptyTypeEnv smEmpty smEmpty smEmpty smEmpty smEmpty emptyClassEnv smEmpty smEmpty []
      _ = solveRowsDetailed "" emptyTbl smEmpty "" loc ae (reverse cs) (reverse ls)
  in ()

checkActionExports :: Tables -> EffectSigs -> [(SLoc, Str, Str, Ty)] -> ()
checkActionExports tbl sigs exports =
  let check _ (loc, _, g, declared) =
        let sig = case smLookup g sigs of
                    Just sc -> Just sc
                    Nothing -> lookupSig tbl g
        in case sig of
             Just (Scheme _ _ actual) | tyEq (eraseEffects actual) (eraseEffects declared) ->
               checkContract loc actual declared
             _ -> dieLoc loc "foreign export type mismatch"
  in foldl check () exports
