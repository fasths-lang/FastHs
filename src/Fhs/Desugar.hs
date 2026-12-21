module Fhs.Desugar where
import Fhs.Util
import Fhs.StrMap
import Fhs.IntMap
import Fhs.Syntax
import Fhs.Types
import Fhs.Classes
import Fhs.Derive
import Fhs.Rename(patBoundVars)

-- =========================================================================
-- Core AST
-- =========================================================================

data Exp = Exp Ty SLoc Node

eTy :: Exp -> Ty
eTy (Exp t _ _) = t

eLoc :: Exp -> SLoc
eLoc (Exp _ l _) = l

eNode :: Exp -> Node
eNode (Exp _ _ n) = n

data Node
  = CVar Str
  | CLocalInst Str [Ty]
  | CGlobal Str [Ty]
  | CCon Str [Ty]
  | CLit Int
  | CChar Int
  | CStr Str
  | CApp Exp [Exp]
  | CLam SLoc Int [(Str, Ty)] Exp
  | CLet Str Exp Exp
  | CLetPoly Int Str [Str] Exp Exp
  | CLetRec Int [(Str, Exp)] Exp
  | CLetRecPoly Int [(Str, [Str], Exp)] Exp
  | CIf Exp Exp Exp
  | CCase Exp Str [(Str, [(Str, Ty)], Exp)] (Maybe Exp)
  | CTrap Str
  | CAnn Ty Exp
  | CAnnPoly [Str] [Pred] Ty Exp

-- =========================================================================
-- Global Tables
-- =========================================================================

-- Tables typeEnv sigs fcns prims cons dataInfos classes fieldOwners modDefaults foreignExports
data Tables = Tables
  TypeEnv
  (StrMap Scheme)
  (StrMap (SLoc, [Decl]))
  (StrMap Str)
  (StrMap ConInfo)
  (StrMap DataInfo)
  ClassEnv
  (StrMap (Str, [Str]))
  (StrMap [Ty])
  [(SLoc, Str, Str, Ty)]

tblTypeEnv :: Tables -> TypeEnv
tblTypeEnv (Tables te _ _ _ _ _ _ _ _ _) = te

tblSigs :: Tables -> StrMap Scheme
tblSigs (Tables _ s _ _ _ _ _ _ _ _) = s

tblFcns :: Tables -> StrMap (SLoc, [Decl])
tblFcns (Tables _ _ f _ _ _ _ _ _ _) = f

tblPrims :: Tables -> StrMap Str
tblPrims (Tables _ _ _ p _ _ _ _ _ _) = p

tblCons :: Tables -> StrMap ConInfo
tblCons (Tables _ _ _ _ c _ _ _ _ _) = c

tblData :: Tables -> StrMap DataInfo
tblData (Tables _ _ _ _ _ d _ _ _ _) = d

tblClasses :: Tables -> ClassEnv
tblClasses (Tables _ _ _ _ _ _ c _ _ _) = c

tblFieldOwners :: Tables -> StrMap (Str, [Str])
tblFieldOwners (Tables _ _ _ _ _ _ _ fo _ _) = fo

tblDefaults :: Tables -> StrMap [Ty]
tblDefaults (Tables _ _ _ _ _ _ _ _ md _) = md

tblForeignExports :: Tables -> [(SLoc, Str, Str, Ty)]
tblForeignExports (Tables _ _ _ _ _ _ _ _ _ fe) = fe

insertSig :: Str -> Scheme -> Tables -> Tables
insertSig g sc (Tables te sigs fcns prims cons datas ce fo md fe) =
  Tables te (smInsert g sc sigs) fcns prims cons datas ce fo md fe

lookupSig :: Tables -> Str -> Maybe Scheme
lookupSig tbl g = smLookup g (tblSigs tbl)

lookupPrim :: Tables -> Str -> Maybe Str
lookupPrim tbl g = smLookup g (tblPrims tbl)

lookupConInfo :: Tables -> Str -> Maybe ConInfo
lookupConInfo tbl c =
  case smLookup c (tblCons tbl) of
    Just ci -> Just ci
    Nothing ->
      case getTupleArity c of
        Just 0 -> Just (ConInfo "()" "()" [] 0 [] ["()"] False [] False [] [])
        Just n ->
          let tvs = map (\k -> strAppend "$t" (showInt k)) [1..n]
          in Just (ConInfo c c tvs 0 (map TVar tvs) [c] False (map (\_ -> Nothing) tvs) False [] [])
        Nothing -> Nothing

lookupDataInfo :: Tables -> Str -> Maybe DataInfo
lookupDataInfo tbl d =
  case smLookup d (tblData tbl) of
    Just di -> Just di
    Nothing ->
      case getTupleArity d of
        Just 0 -> Just (DataInfo [] ["()"] noLoc False)
        Just n ->
          let tvs = map (\k -> strAppend "$t" (showInt k)) [1..n]
          in Just (DataInfo tvs [d] noLoc False)
        Nothing -> Nothing

builtinCons :: StrMap ConInfo
builtinCons =
  smFromList
    [ ("False", ConInfo "False" "Bool" [] 0 [] ["False", "True"] False [] False [] [])
    , ("True",  ConInfo "True"  "Bool" [] 1 [] ["False", "True"] False [] False [] [])
    , ("[]",    ConInfo "[]"    "[]"   ["a"] 0 [] ["[]", ":"] False [] False [] [])
    , (":",     ConInfo ":"     "[]"   ["a"] 1 [TVar "a", TCon "[]" [TVar "a"]] ["[]", ":"] False [Nothing, Nothing] False [] [])
    ]

builtinDatas :: StrMap DataInfo
builtinDatas =
  smFromList
    [ ("Bool", DataInfo []    ["False", "True"] noLoc False)
    , ("[]",   DataInfo ["a"] ["[]", ":"]       noLoc True)
    ]

recordSelectorDecls :: TypeEnv -> Decl -> [(SLoc, Str, [Decl])]
recordSelectorDecls te (DData loc dctx qd tvs cdecls _) =
  buildRecordSelectors te loc dctx qd tvs cdecls
recordSelectorDecls te (DNewtype loc dctx qd tvs cdecl _) =
  buildRecordSelectors te loc dctx qd tvs [cdecl]
recordSelectorDecls _ _ = []

buildRecordSelectors :: TypeEnv -> SLoc -> [PConstraint] -> Str -> [Str] -> [ConDecl] -> [(SLoc, Str, [Decl])]
buildRecordSelectors te loc dctx qd tvs cdecls =
  let allFields = nubStr (concatMap (\(ConDecl _ _ fs _ _) ->
                            foldr (\(mf, _) acc -> case mf of { Just f -> f : acc; Nothing -> acc }) [] fs) cdecls)
      headTy = foldl (PTApp loc) (PTCon loc (splitCanonQName qd)) (map (PTVar loc) tvs)
      findInCon fn (ConDecl cloc qc fs _ _) =
        let go [] = Nothing
            go ((idx, (mf, ft)) : rs) =
              case mf of
                Just f -> if strEq f fn then Just (cloc, qc, length fs, idx, ft) else go rs
                Nothing -> go rs
        in go (zipIdx fs)
      mkSelector fn =
        let matches = foldr (\cd acc -> case findInCon fn cd of { Just m -> m : acc; Nothing -> acc }) [] cdecls
        in case matches of
             [] -> dieLoc loc (strAppend "internal error: missing record field " fn)
             ((_, _, _, _, firstFT) : rest) ->
               let (_, fctx, firstInnerFT) = splitForallPType firstFT
                   firstTy = expandTy loc te (ptypeToTy firstInnerFT)
                   checkSame (cl, _, _, _, ft) =
                     if tyEq firstTy (expandTy cl te (ptypeToTy ft)) then ()
                     else dieLoc cl (strAppend "conflicting field types for record field: " (unqualName fn))
                   _ = map checkSame rest
                   sigD = DSig loc [fn] (dctx ++ fctx) (PTFun loc headTy firstInnerFT)
                   mkEqn (cloc, qc, arity, idx, _) =
                     let pats = map (\j -> if j == idx then PVar cloc "$f" else PWild cloc) (if arity <= 0 then [] else [0 .. arity - 1])
                     in DEqn cloc fn [PCon cloc (splitCanonQName qc) pats]
                          (Rhs cloc [GuardedRhs cloc [] (EVar cloc (QName Nothing "$f"))] [])
                   eqns0 = map mkEqn matches
                   eqns = if length matches < length cdecls
                          then eqns0 ++ [DEqn loc fn [PWild loc]
                                 (Rhs loc [GuardedRhs loc []
                                   (EApp loc (EVar loc (QName (Just "FastPrelude") "panic"))
                                     (EStr loc (strAppend "record selector: missing field " (unqualName fn))))] [])]
                          else eqns0
               in (loc, fn, sigD : eqns)
  in map mkSelector allFields

addRecordSelector :: Tables -> (SLoc, Str, [Decl]) -> Tables
addRecordSelector tbl (loc, fn, ds) =
  if smMember fn (tblSigs tbl) || smMember fn (tblFcns tbl) || smMember fn (tblPrims tbl)
  then dieLoc loc (strAppend "duplicate definition for record field: " (unqualName fn))
  else foldl addDeclTable tbl ds

collectModDefaults :: TypeEnv -> ClassEnv -> [Module] -> StrMap [Ty]
collectModDefaults te classes mods =
  let checkDefaultTy loc pt =
        let t = expandTy loc te (ptypeToTy pt)
        in if not (null (freeTyVarsTy t))
           then dieLoc loc (strAppend "default type must be monomorphic: " (showTy t))
           else if not (hasGroundInstance classes (IsIn "FastPrelude.Num" [t]))
           then dieLoc loc (strAppend "default type is not an instance of Num: " (showTy t))
           else t
      addMod m (Module _ mname _ _ items) =
        let go [] = m
            go (DDefault loc pts : _) = smInsert mname (map (checkDefaultTy loc) pts) m
            go (_ : rs) = go rs
        in go items
  in foldl addMod smEmpty mods

buildTables :: [Module] -> Tables
buildTables mods =
  let tenv = foldl addModTypeEnv emptyTypeEnv mods
      decls = concatMap (\(Module _ _ _ _ items) -> items) mods
      useShowS = hasShowSClass decls
      generated = deriveBuiltins useShowS tenv decls ++ map (deriveDecl useShowS tenv) decls
      ds = decls ++ concatMap fst generated
      base0 = foldl addDeclTable (Tables tenv smEmpty smEmpty smEmpty builtinCons builtinDatas emptyClassEnv smEmpty smEmpty []) ds
      recSels = concatMap (recordSelectorDecls tenv) decls
      base = foldl addRecordSelector base0 recSels
      classes = buildClassEnv tenv (tblData base) ds (concatMap snd generated)
      modDefaults = collectModDefaults tenv classes mods
      tbl1 = foldl addClassBinding base (classBindings classes)
      -- Reverse accumulated equation lists so they stay in source order
      fcnsRev = smFromList (map (\(k, (loc, eqs)) -> (k, (loc, reverse eqs))) (smToList (tblFcns tbl1)))
      tbl2 = Tables tenv (tblSigs tbl1) fcnsRev (tblPrims tbl1) (tblCons tbl1) (tblData tbl1) classes (tblFieldOwners tbl1) modDefaults (reverse (tblForeignExports tbl1))
  in markBoxedData tbl2

addModTypeEnv :: TypeEnv -> Module -> TypeEnv
addModTypeEnv te (Module _ _ _ _ decls) = foldl addDeclTypeEnv te decls

addDeclTypeEnv :: TypeEnv -> Decl -> TypeEnv
addDeclTypeEnv te@(TypeEnv syns reps) d =
  case d of
    DType _ nm vs pty ->
      TypeEnv (smInsert nm (vs, ptypeToTy pty) syns) reps
    DNewtype loc _ nm vs (ConDecl _ _ fts _ _) _ ->
      case fts of
        [(_, ft)] ->
          let (qvs, _, _) = splitForallPType ft
              rkSub = map (\v -> (v, TVar (strConcat ["$rk#", nm, "#", v]))) qvs
              rep = substTy rkSub (ptypeToTy ft)
          in TypeEnv syns (smInsert nm (vs, rep) reps)
        _         -> dieLoc loc "newtype must have exactly one field"
    _ -> te

addClassBinding :: Tables -> (Str, Scheme, [Decl]) -> Tables
addClassBinding tbl (nm, sig, ds) =
  let addEqn t (DEqn l _ ps rhs) = addDeclTable t (DEqn l nm ps rhs)
      addEqn _ _ = die "internal error: invalid method equation"
  in if smMember nm (tblSigs tbl) || smMember nm (tblFcns tbl) || smMember nm (tblPrims tbl)
     then die (strAppend "duplicate method or top-level binding: " nm)
     else foldl addEqn (insertSig nm sig tbl) ds

isPrimDecl :: Decl -> Maybe (Str, Str)
isPrimDecl (DEqn _ nm [] (Rhs _ [GuardedRhs _ [] (EPrim _ p)] [])) = Just (nm, p)
isPrimDecl _ = Nothing

addFieldOwners :: SLoc -> Str -> [Str] -> [Str] -> StrMap (Str, [Str]) -> StrMap (Str, [Str])
addFieldOwners loc qd allCs fns fo0 =
  foldl (\m fn ->
           case smLookup fn m of
             Just (prev, _) ->
               if strEq prev qd then m
               else dieLoc loc (strAppend "duplicate record field name: " (unqualName fn))
             Nothing -> smInsert fn (qd, allCs) m)
        fo0 fns

addDeclTable :: Tables -> Decl -> Tables
addDeclTable tbl@(Tables te sigs fcns prims cons datas ce fo md fe) d =
  case d of
    DSig loc nms ctx pty ->
      let sc = ptypeToScheme loc te ctx pty
          sigs1 = foldl (\m nm -> smInsert nm sc m) sigs nms
      in Tables te sigs1 fcns prims cons datas ce fo md fe
    DEqn loc nm _ _ ->
      case isPrimDecl d of
        Just (_, p) ->
          Tables te sigs fcns (smInsert nm p prims) cons datas ce fo md fe
        Nothing ->
          let fcns1 =
                case smLookup nm fcns of
                  Nothing        -> smInsert nm (loc, [d]) fcns
                  Just (l0, acc) -> smInsert nm (l0, d : acc) fcns
          in Tables te sigs fcns1 prims cons datas ce fo md fe
    DData loc dctx qd tvs cdecls _ ->
      let allCs = map (\(ConDecl _ c _ _ _) -> c) cdecls
          di = DataInfo tvs allCs loc False
          dpreds = map (\(PConstraint cl cq cts) -> IsIn (showQName cq) (map (\pt -> expandTy cl te (ptypeToTy pt)) cts)) dctx
          addCon m (tag, ConDecl cloc qc fts isRec _) =
            let ftys = map (\(_, ft) -> expandTy cloc te (ptypeToTy ft)) fts
                fnames = map fst fts
                cpreds =
                  if null dpreds then []
                  else let fvs = nubStr (concatMap freeTyVarsTy ftys)
                       in filter (\p -> let pvs = freeTyVarsPred p
                                        in not (null pvs) && all (\v -> elemStr v fvs) pvs) dpreds
            in smInsert qc (ConInfo qc qd tvs tag ftys allCs False fnames isRec [] cpreds) m
          cons1 = foldl addCon cons (zipIdx cdecls)
          allFns = nubStr (concatMap (\(ConDecl _ _ fs _ _) ->
                             foldr (\(mf, _) acc -> case mf of { Just f -> f : acc; Nothing -> acc }) [] fs) cdecls)
          fo1 = addFieldOwners loc qd allCs allFns fo
      in Tables te sigs fcns prims cons1 (smInsert qd di datas) ce fo1 md fe
    DNewtype loc dctx qd tvs (ConDecl cloc qc fts isRec _) _ ->
      let rkVs = case fts of
                   [(_, ft)] -> let (qvs, _, _) = splitForallPType ft in qvs
                   _         -> []
          ftys = map (\(_, ft) -> expandTy cloc te (ptypeToTy ft)) fts
          fnames = map fst fts
          dpreds = map (\(PConstraint cl cq cts) -> IsIn (showQName cq) (map (\pt -> expandTy cl te (ptypeToTy pt)) cts)) dctx
          cpreds =
            if null dpreds then []
            else let fvs = nubStr (concatMap freeTyVarsTy ftys)
                 in filter (\p -> let pvs = freeTyVarsPred p
                                  in not (null pvs) && all (\v -> elemStr v fvs) pvs) dpreds
          ci = ConInfo qc qd tvs 0 ftys [qc] True fnames isRec rkVs cpreds
          datas1 = smInsert qd (DataInfo tvs [qc] loc False) datas
          allFns = foldr (\(mf, _) acc -> case mf of { Just f -> f : acc; Nothing -> acc }) [] fts
          fo1 = addFieldOwners loc qd [qc] allFns fo
      in Tables te sigs fcns prims (smInsert qc ci cons) datas1 ce fo1 md fe
    DForeignImport loc conv _ _ _ | not (strEq conv "ccall") ->
      dieLoc loc (strAppend "unsupported foreign calling convention: " conv)
    DForeignImport loc _ ent qnm pty ->
      let sc = ptypeToScheme loc te [] pty
          sigs1 = smInsert qnm sc sigs
          prims1 = smInsert qnm (strAppend "ffi.import:" ent) prims
      in Tables te sigs1 fcns prims1 cons datas ce fo md fe
    DForeignExport loc conv _ _ _ | not (strEq conv "ccall") ->
      dieLoc loc (strAppend "unsupported foreign calling convention: " conv)
    DForeignExport loc _ cname qnm pty ->
      let ty = expandTy loc te (ptypeToTy pty)
      in Tables te sigs fcns prims cons datas ce fo md ((loc, cname, qnm, ty) : fe)
    _ -> tbl

markBoxedData :: Tables -> Tables
markBoxedData (Tables te sigs fcns prims cons datas ce fo md fe) =
  let dList = smToList datas
      n = length dList
      nameToIdx = foldl (\m (i, (nm, _)) -> smInsert nm i m) smEmpty (zipIdx dList)
      conDeps c =
        case smLookup c cons of
          Nothing -> []
          Just ci -> concatMap collectTConNames (ciFields ci)
      depsOf di =
        let raw = nubStr (concatMap conDeps (diCons di))
            go []     acc = reverse acc
            go (x:xs) acc =
              case smLookup x nameToIdx of
                Just j  -> go xs (j : acc)
                Nothing -> go xs acc
        in go raw []
      adj = map (\(i, (_, di)) -> (i, depsOf di)) (zipIdx dList)
      sccs = stronglyConnCompInt n adj
      boxedIdx = foldl (\m scc ->
                          case scc of
                            CyclicSCC is -> foldl (\m1 i -> imInsert i () m1) m is
                            AcyclicSCC _ -> m)
                       imEmpty sccs
      datas1 = foldl (\m (i, (nm, DataInfo vs cs l _)) ->
                        smInsert nm (DataInfo vs cs l (imMember i boxedIdx)) m)
                     smEmpty (zipIdx dList)
  in Tables te sigs fcns prims cons datas1 ce fo md fe

-- =========================================================================
-- Conversion State & Fresh Helpers
-- =========================================================================

-- ConvState nextId nextMeta
data ConvState = ConvState Int Int

csNextId :: ConvState -> Int
csNextId (ConvState i _) = i

csNextMeta :: ConvState -> Int
csNextMeta (ConvState _ m) = m

freshId :: ConvState -> (Int, ConvState)
freshId (ConvState i m) = (i, ConvState (i + 1) m)

freshLocal :: Str -> ConvState -> (Str, ConvState)
freshLocal base (ConvState i m) =
  (strConcat [base, "#", showInt i], ConvState (i + 1) m)

freshMeta :: ConvState -> (Ty, ConvState)
freshMeta (ConvState i m) = (TMeta m, ConvState i (m + 1))

freshMetas :: Int -> ConvState -> ([Ty], ConvState)
freshMetas n st0 =
  let go k st acc =
        if k <= 0 then (reverse acc, st)
        else let (t, st1) = freshMeta st
             in go (k - 1) st1 (t : acc)
  in go n st0 []

mkExp :: SLoc -> Node -> ConvState -> (Exp, ConvState)
mkExp loc nd st =
  let (t, st1) = freshMeta st
  in (Exp t loc nd, st1)

mkVar :: SLoc -> Str -> ConvState -> (Exp, ConvState)
mkVar loc x st = mkExp loc (CVar x) st

mkPatternFail :: SLoc -> ConvState -> (Exp, ConvState)
mkPatternFail loc st =
  let msg = if isNoLoc loc then "pattern match failure"
            else strAppend (showLoc loc) ": pattern match failure"
  in mkExp loc (CTrap msg) st

convConInfo :: SLoc -> ConInfo -> ConvState -> (Exp, ConvState)
convConInfo loc ci st =
  let (ms, st1) = freshMetas (length (ciTyVars ci)) st
      mkSkolems []     s acc = (reverse acc, s)
      mkSkolems (_:rs) s acc =
        let (uid, s1) = freshId s
        in mkSkolems rs s1 (TVar (strAppend "$rk#" (showInt uid)) : acc)
      (sks, st2) = mkSkolems (ciRank2Vars ci) st1 []
  in mkExp loc (CCon (ciName ci) (ms ++ sks)) st2

convGlobal :: Tables -> SLoc -> Str -> ConvState -> (Exp, ConvState)
convGlobal tbl loc g st =
  case lookupSig tbl g of
    Just (Scheme tvs _ _) ->
      let (ms, st1) = freshMetas (length tvs) st
      in mkExp loc (CGlobal g ms) st1
    Nothing -> dieLoc loc (strAppend "unknown global identifier: " g)

-- =========================================================================
-- First-Order Continuations for Pattern Match & Local Binding Desugaring
-- =========================================================================

type LocalEnv = [(Str, Str)]

data FailAction
  = FailTrap SLoc
  | FailMsg SLoc Str
  | FailVar SLoc Str
  | FailCall SLoc Str
  | FailRows LocalEnv SLoc [Str] [([Pat], Rhs)] FailAction
  | FailGuards LocalEnv SLoc [GuardedRhs] FailAction

data MatchBody
  = BodyRhs SLoc Rhs FailAction
  | BodyPatBind SLoc [(Str, Str, Maybe (SLoc, Scheme))] Exp
  | BodyGuardStmts SLoc [Stmt] Expr FailAction
  | BodyListComp SLoc Expr [Stmt] Str

data BindCont
  = BCExpr Expr
  | BCGuards SLoc [GuardedRhs] FailAction
  | BCGuardStmts SLoc [Stmt] Expr FailAction
  | BCListComp SLoc Expr [Stmt] Str

runFail :: Tables -> FailAction -> ConvState -> (Exp, ConvState)
runFail _ (FailTrap loc) st = mkPatternFail loc st
runFail _ (FailMsg loc msg) st =
  let full = if isNoLoc loc then msg else strConcat [showLoc loc, ": ", msg]
  in mkExp loc (CTrap full) st
runFail _ (FailVar loc v) st = mkVar loc v st
runFail tbl (FailCall loc jn) st =
  let (fv, st1) = mkVar loc jn st
      unitCI = case lookupConInfo tbl "()" of
                 Just ci -> ci
                 Nothing -> die "internal error: unit constructor missing"
      (unitE, st2) = convConInfo loc unitCI st1
  in mkExp loc (CApp fv [unitE]) st2
runFail tbl (FailRows env loc xs rows tailFail) st =
  matchRows tbl env loc xs rows tailFail st
runFail tbl (FailGuards env loc grhss tailFail) st =
  convGuardRhss tbl env loc grhss tailFail st

runMatchBody :: Tables -> LocalEnv -> MatchBody -> ConvState -> (Exp, ConvState)
runMatchBody tbl env (BodyRhs loc rhs failAct) st =
  convRhs tbl env loc rhs failAct st
runMatchBody _ env (BodyPatBind loc pmap acc) st =
  bindPreAllocated loc env pmap acc st
runMatchBody tbl env (BodyGuardStmts loc stmts rhs failAct) st =
  convGuardStmts tbl env loc stmts rhs failAct st
runMatchBody tbl env (BodyListComp loc e quals accVar) st =
  convListCompStmts tbl env loc e quals accVar st

runBindCont :: Tables -> LocalEnv -> BindCont -> ConvState -> (Exp, ConvState)
runBindCont tbl env (BCExpr e) st = convExpr tbl env e st
runBindCont tbl env (BCGuards loc grhss failAct) st = convGuardRhss tbl env loc grhss failAct st
runBindCont tbl env (BCGuardStmts loc stmts rhs failAct) st = convGuardStmts tbl env loc stmts rhs failAct st
runBindCont tbl env (BCListComp loc e quals accVar) st = convListCompStmts tbl env loc e quals accVar st

-- =========================================================================
-- Equation & Expression Desugaring
-- =========================================================================

convTopEqns :: Tables -> SLoc -> [Decl] -> ConvState -> (Exp, ConvState)
convTopEqns tbl loc eqns st = convEqns tbl [] loc eqns st

extractEqnRow :: Decl -> ([Pat], Rhs)
extractEqnRow (DEqn _ _ ps rhs) = (ps, rhs)
extractEqnRow _                 = die "internal error: non-equation in convEqns"

checkSameArity :: SLoc -> Int -> [([Pat], Rhs)] -> Bool
checkSameArity _   _ []            = True
checkSameArity loc n ((ps, _) : r) =
  if length ps /= n then dieLoc loc "equations have different numbers of arguments"
  else checkSameArity loc n r

convEqns :: Tables -> LocalEnv -> SLoc -> [Decl] -> ConvState -> (Exp, ConvState)
convEqns _ _ loc [] st = mkExp loc (CTrap "empty function definition") st
convEqns tbl env loc eqns st =
  let rows = map extractEqnRow eqns
  in case rows of
       [] -> mkExp loc (CTrap "empty function definition") st
       ((ps0, rhs0) : restRows) ->
         let n = length ps0
         in if not (checkSameArity loc n restRows) then dieLoc loc "arity mismatch"
            else if n == 0 then
              case rows of
                [([], r0)] -> convRhs tbl env loc r0 (FailTrap loc) st
                _          -> matchRows tbl env loc [] rows (FailTrap loc) st
            else
              let mkParams k s acc =
                    if k > n then (reverse acc, s)
                    else let (v, s1) = freshLocal (strAppend "$q" (showInt k)) s
                             (m, s2) = freshMeta s1
                         in mkParams (k + 1) s2 ((v, m) : acc)
                  (params, st1) = mkParams 1 st []
                  (uid, st2) = freshId st1
                  (body, st3) = matchRows tbl env loc (map fst params) rows (FailTrap loc) st2
              in mkExp loc (CLam loc uid params body) st3

fromIntegerUsesInteger :: Tables -> Bool
fromIntegerUsesInteger tbl =
  case lookupSig tbl "FastPrelude.fromInteger" of
    Just (Scheme _ _ (TFun (TCon nm _) _)) -> strEq nm "FastPrelude.Integer"
    _ -> False

parseWrapInt64 :: Str -> Int
parseWrapInt64 s = snd (parseWrapInt128 s)

-- Parse directly into two limbs, modulo 2^128. A digit times the radix
-- fits in each half-word, even when bootstrapping from a 64-bit compiler.
parseWrapInt128 :: Str -> (Int, Int)
parseWrapInt128 s =
  let n = strLen s
      (isNeg, i0) = if n > 0 && strAt s 0 == '-' then (True, 1) else (False, 0)
      (base, start) =
        if i0 + 1 < n && strAt s i0 == '0' then
          let b = strAt s (i0 + 1)
          in if b == 'x' || b == 'X' then (16, i0 + 2)
             else if b == 'o' || b == 'O' then (8, i0 + 2)
             else if b == 'b' || b == 'B' then (2, i0 + 2)
             else (10, i0)
        else (10, i0)
      dval c =
        if isDigit c then ord c - ord '0'
        else if c >= 'a' && c <= 'f' then 10 + (ord c - ord 'a')
        else 10 + (ord c - ord 'A')
      go j hi lo =
        if j >= n then (hi,lo) else
          let low = andI lo 4294967295 * base + dval (strAt s j)
              high = shrI lo 32 * base + shrI low 32
          in go (j+1) (hi * base + shrI high 32) (orI (shlI high 32) (andI low 4294967295))
      (hi,lo) = go start 0 0
  in if isNeg then (negate hi - (if lo == 0 then 0 else 1), negate lo) else (hi,lo)

-- Keep the integer payload of fromInteger monomorphic, including when
-- compiling a program that opts out of FastPrelude.
convNumber :: Tables -> SLoc -> Node -> ConvState -> (Exp, ConvState)
convNumber tbl loc payload st =
  let (raw, st1) = mkExp loc payload st
      hook = case payload of { CLit _ -> "FastPrelude.fromInteger"; _ -> "FastPrelude.fromDecimal" }
  in case lookupSig tbl hook of
       Just _ ->
         case payload of
           CLit _ | fromIntegerUsesInteger tbl ->
             let (fi, st2)  = convGlobal tbl loc "FastPrelude.fromInt" st1
                 (arg, st3) = mkExp loc (CApp fi [raw]) st2
                 (fn, st4)  = convGlobal tbl loc hook st3
             in mkExp loc (CApp fn [arg]) st4
           _ ->
             let (fn, st2) = convGlobal tbl loc hook st1
             in mkExp loc (CApp fn [raw]) st2
       Nothing -> case payload of
                    CLit _ -> (raw, st1)
                    _ -> dieLoc loc "floating-point literal requires FastPrelude.fromDecimal"

convBigInt :: Tables -> SLoc -> Str -> ConvState -> (Exp, ConvState)
convBigInt tbl loc s st =
  if fromIntegerUsesInteger tbl then
    let (raw, st1) = mkExp loc (CStr s) st
        (fs, st2)  = convGlobal tbl loc "FastPrelude.integerFromStr" st1
        (arg, st3) = mkExp loc (CApp fs [raw]) st2
        (fn, st4)  = convGlobal tbl loc "FastPrelude.fromInteger" st3
    in mkExp loc (CApp fn [arg]) st4
  else convNumber tbl loc (CLit (parseWrapInt64 s)) st

convExpr :: Tables -> LocalEnv -> Expr -> ConvState -> (Exp, ConvState)
convExpr tbl env expr st =
  case expr of
    EParen _ e -> convExpr tbl env e st
    ESig loc e pty ->
      let (ce, st1) = convExpr tbl env e st
          annTy = expandTy loc (tblTypeEnv tbl) (ptypeToTy pty)
      in mkExp loc (CAnn annTy ce) st1
    EVar loc (QName Nothing v) ->
      case lookupStr v env of
        Just x  -> mkVar loc x st
        Nothing -> dieLoc loc (strAppend "unbound local variable: " v)
    EVar loc q@(QName (Just _) _) ->
      convGlobal tbl loc (showQName q) st
    ECon loc q ->
      let cnm = showQName q
      in case lookupConInfo tbl cnm of
           Just ci -> convConInfo loc ci st
           Nothing -> dieLoc loc (strAppend "unknown constructor: " cnm)
    EInt loc n -> convNumber tbl loc (CLit n) st
    EBigInt loc s -> convBigInt tbl loc s st
    EFloat loc s -> convNumber tbl loc (CStr s) st
    EChar loc n ->
      if smMember "FastPrelude.Char" (teSyns (tblTypeEnv tbl))
      then mkExp loc (CLit n) st
      else mkExp loc (CChar n) st
    EStr loc s ->
      case lookupSig tbl "FastPrelude.fromStrLit" of
        Just _ ->
          let (raw, st1) = mkExp loc (CStr s) st
              (fn,  st2) = convGlobal tbl loc "FastPrelude.fromStrLit" st1
          in mkExp loc (CApp fn [raw]) st2
        Nothing -> mkExp loc (CStr s) st
    EPrim loc p -> dieLoc loc (strAppend "unexpected bare primitive: " p)
    ENeg loc e ->
      let allZeroDigits s =
            let n = strLen s
                go i = if i >= n then n > 0 else strAt s i == '0' && go (i + 1)
            in go 0
      in case stripEParen e of
           EInt _ n | n /= 0 -> convNumber tbl loc (CLit (negate n)) st
           EBigInt _ s | not (allZeroDigits s) -> convBigInt tbl loc (strAppend "-" s) st
           EFloat _ s -> convNumber tbl loc (CStr (strAppend "-" s)) st
           _ ->
             let (negFn, st1) = convGlobal tbl loc "FastPrelude.negate" st
                 (ce, st2)    = convExpr tbl env e st1
             in mkExp loc (CApp negFn [ce]) st2
    EApp _ _ _ ->
      let (f, args) = peelAppExpr expr []
          (cf, st1) = convExpr tbl env f st
          (cargs, st2) = convExprList tbl env args st1
      in mkExp (eLoc cf) (CApp cf cargs) st2
    ELam loc pats body ->
      let fakeEqn = DEqn loc "$lam" pats (Rhs loc [GuardedRhs loc [] body] [])
      in convEqns tbl env loc [fakeEqn] st
    ELet _ ds body ->
      convBinds tbl env ds (BCExpr body) st
    EIf loc c t e ->
      let (cc, st1) = convExpr tbl env c st
          (ct, st2) = convExpr tbl env t st1
          (ce, st3) = convExpr tbl env e st2
      in mkExp loc (CIf cc ct ce) st3
    ECase loc s alts ->
      let (cs, st1) = convExpr tbl env s st
          (x, st2)  = freshLocal "$scrut" st1
          rows = map (\(Alt aloc p grhss whs) -> ([p], Rhs aloc grhss whs)) alts
          (body, st3) = matchRows tbl env loc [x] rows (FailTrap loc) st2
      in mkExp loc (CLet x cs body) st3
    EDo loc stmts ->
      convExpr tbl env (desugarDo tbl loc stmts) st
    EMultiIf loc grhss ->
      convGuardRhss tbl env loc grhss (FailMsg loc "non-exhaustive guards in multi-way if") st
    ETypeApp loc _ _ ->
      convTypeApp tbl loc expr st
    ETuple loc [] ->
      case lookupConInfo tbl "()" of
        Just ci -> convConInfo loc ci st
        Nothing -> die "internal error: unit constructor missing"
    ETuple loc es ->
      let tc = tupleConName (length es)
          conCI = case lookupConInfo tbl tc of
                    Just ci -> ci
                    Nothing -> die "internal error: tuple constructor missing"
          (conE, st1) = convConInfo loc conCI st
          (ces, st2)  = convExprList tbl env es st1
      in mkExp loc (CApp conE ces) st2
    EList loc es ->
      convListExpr tbl env loc es st
    EListComp loc e quals ->
      convListComp tbl env loc e quals st
    EEnumFromTo loc a b ->
      let (fn, st1) = convGlobal tbl loc "FastPrelude.enumFromTo" st
          (ca, st2) = convExpr tbl env a st1
          (cb, st3) = convExpr tbl env b st2
      in mkExp loc (CApp fn [ca, cb]) st3
    EEnumFromThenTo loc a b c ->
      let (fn, st1) = convGlobal tbl loc "FastPrelude.enumFromThenTo" st
          (ca, st2) = convExpr tbl env a st1
          (cb, st3) = convExpr tbl env b st2
          (cc, st4) = convExpr tbl env c st3
      in mkExp loc (CApp fn [ca, cb, cc]) st4
    ESectL loc e qop ->
      let (v, st1) = freshLocal "$sl" st
          opE = if isConName (qnameBase qop) then ECon loc qop else EVar loc qop
          lam = ELam loc [PVar loc v] (EApp loc (EApp loc opE e) (EVar loc (QName Nothing v)))
      in convExpr tbl env lam st1
    ESectR loc qop e ->
      let (v, st1) = freshLocal "$sr" st
          opE = if isConName (qnameBase qop) then ECon loc qop else EVar loc qop
          lam = ELam loc [PVar loc v] (EApp loc (EApp loc opE (EVar loc (QName Nothing v))) e)
      in convExpr tbl env lam st1
    ERecCon loc q binds _ ->
      convRecCon tbl env loc q binds st
    ERecUpd loc e binds ->
      convRecUpd tbl env loc e binds st
    EInfixChain loc _ _ _ ->
      dieLoc loc "internal error: unresolved infix chain reached Desugar"

checkUniqueFieldBinds :: Str -> [(SLoc, QName, a)] -> [(SLoc, Str, a)]
checkUniqueFieldBinds ctx binds =
  let go [] _ acc = reverse acc
      go ((fl, qf, v) : rs) seen acc =
        let fn = showQName qf
        in if smMember fn seen
           then dieLoc fl (strConcat ["duplicate field '", unqualName fn, "' in ", ctx])
           else go rs (smInsert fn () seen) ((fl, fn, v) : acc)
  in go binds smEmpty []

conHasField :: ConInfo -> Str -> Bool
conHasField ci fn =
  any (\mf -> case mf of { Just f -> strEq f fn; Nothing -> False }) (ciFieldNames ci)

convRecCon :: Tables -> LocalEnv -> SLoc -> QName -> [(SLoc, QName, Expr)] -> ConvState -> (Exp, ConvState)
convRecCon tbl env loc q binds st0 =
  let cnm = showQName q
  in case lookupConInfo tbl cnm of
       Nothing -> dieLoc loc (strAppend "unknown constructor: " cnm)
       Just ci ->
         let fbinds = checkUniqueFieldBinds "record construction" binds
             _ = map (\(fl, fn, _) ->
                        if conHasField ci fn then ()
                        else dieLoc fl (strConcat ["constructor '", unqualName cnm, "' has no field '", unqualName fn, "'"]))
                     fbinds
             convFields [] st acc = (reverse acc, st)
             convFields ((_, fn, e) : rs) st acc =
               let (ce, st1) = convExpr tbl env e st
                   (v, st2) = freshLocal "$rc" st1
               in convFields rs st2 ((fn, v, ce) : acc)
             (evaluated, st1) = convFields fbinds st0 []
             lookupArg mf =
               case mf of
                 Nothing -> dieLoc loc (strConcat ["constructor '", unqualName cnm, "' is not a record constructor"])
                 Just fn ->
                   let go [] = dieLoc loc (strConcat ["missing field '", unqualName fn, "' in record construction"])
                       go ((f, v, _) : rs) = if strEq f fn then v else go rs
                   in go evaluated
             argVars = map lookupArg (ciFieldNames ci)
             (conE, st2) = convConInfo loc ci st1
             mkArgExps [] st acc = (reverse acc, st)
             mkArgExps (v:vs) st acc =
               let (ve, stA) = mkVar loc v st
               in mkArgExps vs stA (ve : acc)
             (argExps, st3) = mkArgExps argVars st2 []
             (appE, st4) = if null argExps then (conE, st3) else mkExp loc (CApp conE argExps) st3
             wrapLets [] body st = (body, st)
             wrapLets ((_, v, ce) : rs) body st =
               let (inner, stA) = wrapLets rs body st
               in mkExp loc (CLet v ce inner) stA
         in wrapLets evaluated appE st4

convRecUpd :: Tables -> LocalEnv -> SLoc -> Expr -> [(SLoc, QName, Expr)] -> ConvState -> (Exp, ConvState)
convRecUpd tbl env loc target binds st0 =
  let fbinds = checkUniqueFieldBinds "record update" binds
  in case fbinds of
       [] -> dieLoc loc "empty record update is not allowed"
       ((fl0, fn0, _) : restFbinds) ->
         case smLookup fn0 (tblFieldOwners tbl) of
           Nothing -> dieLoc fl0 (strAppend "unknown record field: " (unqualName fn0))
           Just (ownerTy, allCons) ->
             let _ = map (\(fl, fn, _) ->
                            case smLookup fn (tblFieldOwners tbl) of
                              Nothing -> dieLoc fl (strAppend "unknown record field: " (unqualName fn))
                              Just (ot, _) ->
                                if strEq ot ownerTy then ()
                                else dieLoc fl "record update fields belong to different types")
                         restFbinds
                 updNames = map (\(_, fn, _) -> fn) fbinds
                 conMatches cnm =
                   case lookupConInfo tbl cnm of
                     Nothing -> False
                     Just ci -> all (conHasField ci) updNames
                 matchingCons = filter conMatches allCons
             in if null matchingCons then dieLoc loc "no constructor has all fields in record update"
                else
                  let (cTarget, st1) = convExpr tbl env target st0
                      (recVar, st2) = freshLocal "$rec" st1
                      evalUpds [] _ st acc = (reverse acc, st)
                      evalUpds ((_, fn, ve) : rs) idx st acc =
                        let (cve, stA) = convExpr tbl env ve st
                            (uv, stB) = freshLocal "$ru" stA
                            key = strAppend "$ru_k_" (showInt idx)
                        in evalUpds rs (idx + 1) stB ((fn, key, uv, cve) : acc)
                      (upds, st3) = evalUpds fbinds 0 st2 []
                      env' = map (\(_, key, uv, _) -> (key, uv)) upds ++ env
                      findUpdKey fn =
                        let go [] = Nothing
                            go ((f, key, _, _) : rs) = if strEq f fn then Just key else go rs
                        in go upds
                      mkRow cnm =
                        case lookupConInfo tbl cnm of
                          Nothing -> dieLoc loc (strAppend "internal error: missing constructor " cnm)
                          Just ci ->
                            let mkField (j, mf) =
                                  case mf of
                                    Just fn ->
                                      case findUpdKey fn of
                                        Just ukey -> (PWild loc, EVar loc (QName Nothing ukey))
                                        Nothing ->
                                          let fv = strAppend "$rf_k_" (showInt j)
                                          in (PVar loc fv, EVar loc (QName Nothing fv))
                                    Nothing ->
                                      let fv = strAppend "$rf_k_" (showInt j)
                                      in (PVar loc fv, EVar loc (QName Nothing fv))
                                pairs = map mkField (zipIdx (ciFieldNames ci))
                                pat = PCon loc (splitCanonQName cnm) (map fst pairs)
                                body = foldl (EApp loc) (ECon loc (splitCanonQName cnm)) (map snd pairs)
                            in ([pat], Rhs loc [GuardedRhs loc [] body] [])
                      rows = map mkRow matchingCons
                      failAct = FailMsg loc "record update: constructor does not have updated field"
                      (matched, st4) = matchRows tbl env' loc [recVar] rows failAct st3
                      wrapUpds [] body st = (body, st)
                      wrapUpds ((_, _, uv, cve) : rs) body st =
                        let (inner, stA) = wrapUpds rs body st
                        in mkExp loc (CLet uv cve inner) stA
                      (withUpds, st5) = wrapUpds upds matched st4
                  in mkExp loc (CLet recVar cTarget withUpds) st5

stripEParen :: Expr -> Expr
stripEParen (EParen _ e) = stripEParen e
stripEParen e            = e

peelAppExpr :: Expr -> [Expr] -> (Expr, [Expr])
peelAppExpr (EApp _ f a) acc = peelAppExpr f (a : acc)
peelAppExpr (EParen _ e) acc = peelAppExpr e acc
peelAppExpr e            acc = (e, acc)

peelTypeApps :: Expr -> [(SLoc, PType)] -> (Expr, [(SLoc, PType)])
peelTypeApps (ETypeApp loc e t) acc = peelTypeApps e ((loc, t) : acc)
peelTypeApps (EParen _ e)       acc = peelTypeApps e acc
peelTypeApps e                  acc = (e, acc)

applyExplicitTys :: TypeEnv -> SLoc -> [Ty] -> [(SLoc, PType)] -> [Ty]
applyExplicitTys te loc metas targs =
  if length targs > length metas then
    dieLoc loc (strConcat ["too many type applications: expected at most ", showInt (length metas), ", got ", showInt (length targs)])
  else
    let go ms [] = ms
        go (m : ms) ((tloc, pt) : ts) =
          case pt of
            PTWild _ -> m : go ms ts
            _ ->
              let t = expandTy tloc te (ptypeToTy pt)
              in if not (null (freeTyVarsTy t))
                 then dieLoc tloc "type variables are not allowed in type applications"
                 else t : go ms ts
        go [] _ = []
    in go metas targs

convTypeApp :: Tables -> SLoc -> Expr -> ConvState -> (Exp, ConvState)
convTypeApp tbl loc expr st =
  let (base, targs) = peelTypeApps expr []
      te = tblTypeEnv tbl
  in case base of
       EVar vloc q@(QName (Just _) _) ->
         let (Exp ty eloc nd, st1) = convGlobal tbl vloc (showQName q) st
         in case nd of
              CGlobal g ms -> (Exp ty eloc (CGlobal g (applyExplicitTys te loc ms targs)), st1)
              _ -> dieLoc loc "internal error: unexpected node in convTypeApp"
       ECon cloc q ->
         let cnm = showQName q
         in case lookupConInfo tbl cnm of
              Nothing -> dieLoc cloc (strAppend "unknown constructor: " cnm)
              Just ci ->
                let (Exp ty eloc nd, st1) = convConInfo cloc ci st
                in case nd of
                     CCon c ms -> (Exp ty eloc (CCon c (applyExplicitTys te loc ms targs)), st1)
                     _ -> dieLoc loc "internal error: unexpected node in convTypeApp"
       _ ->
         dieLoc loc "type application requires a polymorphic top-level function or constructor"

convExprList :: Tables -> LocalEnv -> [Expr] -> ConvState -> ([Exp], ConvState)
convExprList tbl env es0 st0 =
  let go []     st acc = (reverse acc, st)
      go (e:es) st acc =
        let (ce, st1) = convExpr tbl env e st
        in go es st1 (ce : acc)
  in go es0 st0 []

convListExpr :: Tables -> LocalEnv -> SLoc -> [Expr] -> ConvState -> (Exp, ConvState)
convListExpr tbl env loc es st0 =
  let nilCI  = case lookupConInfo tbl "[]" of { Just ci -> ci; Nothing -> die "missing []" }
      consCI = case lookupConInfo tbl ":"  of { Just ci -> ci; Nothing -> die "missing :" }
      go []     st = convConInfo loc nilCI st
      go (e:rs) st =
        let (cE, st1)   = convConInfo loc consCI st
            (ce, st2)   = convExpr tbl env e st1
            (rest, st3) = go rs st2
        in mkExp loc (CApp cE [ce, rest]) st3
  in go es st0

convListComp :: Tables -> LocalEnv -> SLoc -> Expr -> [Stmt] -> ConvState -> (Exp, ConvState)
convListComp tbl env loc e quals st0 =
  let nilCI = case lookupConInfo tbl "[]" of { Just ci -> ci; Nothing -> die "missing []" }
      (nilE, st1) = convConInfo loc nilCI st0
      (accV, st2) = freshLocal "$lcacc" st1
      (body, st3) = convListCompStmts tbl env loc e quals accV st2
  in mkExp loc (CLet accV nilE body) st3

convListCompStmts :: Tables -> LocalEnv -> SLoc -> Expr -> [Stmt] -> Str -> ConvState -> (Exp, ConvState)
convListCompStmts tbl env loc e [] accVar st0 =
  let (snocFn, st1) = convGlobal tbl loc "FastPrelude.snoc" st0
      (vAcc,   st2) = mkVar loc accVar st1
      (ce,     st3) = convExpr tbl env e st2
  in mkExp loc (CApp snocFn [vAcc, ce]) st3
convListCompStmts tbl env loc e (s : rest) accVar st0 =
  case s of
    SExpr gloc cond ->
      let (cc, st1) = convExpr tbl env cond st0
          (tE, st2) = convListCompStmts tbl env loc e rest accVar st1
          (fE, st3) = mkVar gloc accVar st2
      in mkExp gloc (CIf cc tE fE) st3
    SLet gloc ds ->
      convBinds tbl env ds (BCListComp gloc e rest accVar) st0
    SBind gloc p xs ->
      let (cxs,    st1) = convExpr tbl env xs st0
          (foldFn, st2) = convGlobal tbl gloc "FastPrelude.foldl" st1
          (vAcc0,  st3) = mkVar gloc accVar st2
          (acc1,   st4) = freshLocal "$lca" st3
          (mAcc1,  st5) = freshMeta st4
          (elV,    st6) = freshLocal "$lce" st5
          (mEl,    st7) = freshMeta st6
          (uid,    st8) = freshId st7
          (lamBody, st9) = matchPats tbl env [(elV, p)] (BodyListComp loc e rest acc1) (FailVar gloc acc1) st8
          (lamE,   st10) = mkExp gloc (CLam gloc uid [(acc1, mAcc1), (elV, mEl)] lamBody) st9
      in mkExp gloc (CApp foldFn [lamE, vAcc0, cxs]) st10

desugarDo :: Tables -> SLoc -> [Stmt] -> Expr
desugarDo _ loc [] = dieLoc loc "empty do block"
desugarDo _ _ [SExpr _ e] = e
desugarDo _ loc [SBind _ _ _] = dieLoc loc "do block must end with an expression"
desugarDo _ loc [SLet _ _]    = dieLoc loc "do block must end with an expression"
desugarDo tbl loc (SExpr l e : rest) =
  let seqOp = EVar l (QName (Just "FastPrelude") ">>")
  in EApp l (EApp l seqOp e) (desugarDo tbl loc rest)
desugarDo tbl loc (SLet l ds : rest) =
  ELet l ds (desugarDo tbl loc rest)
desugarDo tbl loc (SBind l p e : rest) =
  let bindOp = EVar l (QName (Just "FastPrelude") ">>=")
      restE  = desugarDo tbl loc rest
  in if patFailPoints tbl p > 0 && smMember "FastPrelude.fail" (tblSigs tbl) then
       let failE = EApp l (EVar l (QName (Just "FastPrelude") "fail"))
                          (EStr l "pattern match failure in do expression")
       in EApp l (EApp l bindOp e)
            (ELam l [PVar l "$do_v"]
              (ECase l (EVar l (QName Nothing "$do_v"))
                [ Alt l p [GuardedRhs l [] restE] []
                , Alt l (PWild l) [GuardedRhs l [] failE] []
                ]))
     else
       EApp l (EApp l bindOp e) (ELam l [p] restE)

-- =========================================================================
-- Local let/where Bindings with Grouping & SCC Splitting
-- =========================================================================

data LocalDef
  = LDVal SLoc Str [Decl]
  | LDPat SLoc Pat Rhs

data LocalBind
  = BVal SLoc Str Exp
  | BPat SLoc Pat Exp [(Str, Str, Maybe (SLoc, Scheme))]

-- Group local declarations: combine multiple DEqn for same function name, collect local DSigs
groupLocalDecls :: [Decl] -> ([(Str, (SLoc, [PConstraint], PType))], [LocalDef])
groupLocalDecls ds =
  let addSig sigs l ctx pty nm =
        case lookupStr nm sigs of
          Just _  -> dieLoc l (strAppend "duplicate local type signature: " nm)
          Nothing -> (nm, (l, ctx, pty)) : sigs
      go []     sigs acc = (reverse sigs, reverse acc)
      go (d:rs) sigs acc =
        case d of
          DSig l nms ctx pty -> go rs (foldl (\s nm -> addSig s l ctx pty nm) sigs nms) acc
          DPatBind l p r   -> go rs sigs (LDPat l p r : acc)
          DEqn l nm _ _ ->
            let (same, others) = partitionEqn nm rs [] []
            in go others sigs (LDVal l nm (d : same) : acc)
          _ -> die "unsupported local declaration"
      partitionEqn _  []            s o = (reverse s, reverse o)
      partitionEqn nm (x@(DEqn _ nm2 _ _) : rs) s o =
        if strEq nm nm2 then partitionEqn nm rs (x : s) o
        else partitionEqn nm rs s (x : o)
      partitionEqn nm (x : rs) s o = partitionEqn nm rs s (x : o)
  in go ds [] []

localDefNames :: LocalDef -> [Str]
localDefNames (LDVal _ nm _)  = [nm]
localDefNames (LDPat _ p _)   = patBoundVars p

resolveLocalSigs :: Tables -> [Str] -> [(Str, (SLoc, [PConstraint], PType))] -> [(Str, (SLoc, Scheme))]
resolveLocalSigs tbl boundNames = map checkOne
  where
    checkOne (nm, (sloc, ctx, pty)) =
      if not (elemStr nm boundNames)
      then dieLoc sloc (strAppend "local type signature lacks an accompanying binding: " nm)
      else (nm, (sloc, ptypeToScheme sloc (tblTypeEnv tbl) ctx pty))

convBinds :: Tables -> LocalEnv -> [Decl] -> BindCont -> ConvState -> (Exp, ConvState)
convBinds tbl env [] cont st = runBindCont tbl env cont st
convBinds tbl env ds cont st0 =
  let (rawSigs, defs) = groupLocalDecls ds
      origNames = nubStr (concatMap localDefNames defs)
      sigMap = resolveLocalSigs tbl origNames rawSigs
  in if null defs then runBindCont tbl env cont st0
     else
       let mkBindMap []     st acc = (reverse acc, st)
           mkBindMap (v:vs) st acc =
             let (v', st1) = freshLocal v st
             in mkBindMap vs st1 ((v, v') : acc)
           (bindMap, st1) = mkBindMap origNames st0 []
           env' = bindMap ++ env
           convAll []     st acc = (reverse acc, st)
           convAll (d:rs) st acc =
             let (item, stA) = convOneBind tbl env' bindMap sigMap d st
             in convAll rs stA (item : acc)
           (items, st2) = convAll defs st1 []
           n = length items
           indexed = zipIdx items
           defOwner = foldl (\m (idx, (dNames, _, _)) ->
                               foldl (\m1 dn -> smInsert dn idx m1) m dNames)
                            smEmpty indexed
           edges = map (\(idx, (_, uses, _)) ->
                          let deps = foldl (\acc u ->
                                              case smLookup u defOwner of
                                                Just j  -> j : acc
                                                Nothing -> acc)
                                           [] uses
                          in (idx, nubInt (reverse deps)))
                       indexed
           sccs = stronglyConnCompInt n edges
           (inner, st3) = runBindCont tbl env' cont st2
           -- Wrap SCCs inside-out (reverse sccs puts dependencies on the outside!)
           wrapAll []         acc st = (acc, st)
           wrapAll (scc:rest) acc st =
             let (acc1, stA) = wrapSCC tbl env' items scc acc st
             in wrapAll rest acc1 stA
       in wrapAll (reverse sccs) inner st3

convOneBind :: Tables -> LocalEnv -> [(Str, Str)] -> [(Str, (SLoc, Scheme))] -> LocalDef -> ConvState -> (([Str], [Str], LocalBind), ConvState)
convOneBind tbl env' bindMap sigMap (LDVal loc nm eqns) st =
  let (rhs0, st1) = convEqns tbl env' loc eqns st
      (rhs, st2) =
        case lookupStr nm sigMap of
          Just (sloc, Scheme tvs ctx annTy) ->
            if null tvs && null ctx
            then mkExp sloc (CAnn annTy rhs0) st1
            else mkExp sloc (CAnnPoly tvs ctx annTy rhs0) st1
          Nothing -> (rhs0, st1)
      f' = case lookupStr nm bindMap of { Just v -> v; Nothing -> nm }
  in (([f'], freeVarsExp rhs, BVal loc f' rhs), st2)
convOneBind tbl env' bindMap sigMap (LDPat loc p rhs) st =
  let (crhs, st1) = convRhs tbl env' loc rhs (FailTrap loc) st
      pvs = nubStr (patBoundVars p)
      pmap = map (\v -> (v, case lookupStr v bindMap of { Just v' -> v'; Nothing -> v }, lookupStr v sigMap)) pvs
      defs = map (\(_, v', _) -> v') pmap
      uses = freeVarsExp crhs
  in ((defs, uses, BPat loc p crhs pmap), st1)

isLamExp :: Exp -> Bool
isLamExp (Exp _ _ (CLam _ _ _ _))       = True
isLamExp (Exp _ _ (CAnn _ inner))       = isLamExp inner
isLamExp (Exp _ _ (CAnnPoly _ _ _ inner)) = isLamExp inner
isLamExp _                              = False

wrapSCC :: Tables -> LocalEnv -> [([Str], [Str], LocalBind)] -> SCC Int -> Exp -> ConvState -> (Exp, ConvState)
wrapSCC tbl env items (AcyclicSCC idx) acc st =
  let (_, _, lb) = nth items idx
  in case lb of
       BVal loc f' rhs -> mkExp loc (CLet f' rhs acc) st
       BPat loc p crhs pmap ->
         let (t, st1) = freshLocal "$pat" st
             (matched, st2) = matchPats tbl env [(t, p)] (BodyPatBind loc pmap acc) (FailTrap loc) st1
         in mkExp loc (CLet t crhs matched) st2
wrapSCC _ _ items (CyclicSCC idxs) acc st =
  let lbs = map (\i -> let (_, _, lb) = nth items i in lb) idxs
      loc = case lbs of
              (BVal l _ _ : _)   -> l
              (BPat l _ _ _ : _) -> l
              []                 -> noLoc
      checkLam (BVal _ f' rhs) = (f', rhs)
      checkLam (BPat l _ _ _) =
        dieLoc l "recursive value bindings are not supported"
      lams = map checkLam lbs
      (uid, st1) = freshId st
  in mkExp loc (CLetRec uid lams acc) st1

bindPreAllocated :: SLoc -> LocalEnv -> [(Str, Str, Maybe (SLoc, Scheme))] -> Exp -> ConvState -> (Exp, ConvState)
bindPreAllocated _   _        []                     acc st = (acc, st)
bindPreAllocated loc envInner ((orig, pre, mSig):rs) acc st =
  let (inner, st1) = bindPreAllocated loc envInner rs acc st
  in case lookupStr orig envInner of
       Just matchedVar ->
         let (vm, st2) = mkVar loc matchedVar st1
             (valE, st3) =
               case mSig of
                 Just (sloc, Scheme tvs ctx annTy) ->
                   if null tvs && null ctx
                   then mkExp sloc (CAnn annTy vm) st2
                   else mkExp sloc (CAnnPoly tvs ctx annTy vm) st2
                 Nothing -> (vm, st2)
         in mkExp loc (CLet pre valE inner) st3
       Nothing -> (inner, st1)

-- =========================================================================
-- Pattern Match Compiler with Join-Point Sharing (Step A Rule)
-- =========================================================================

conFailCount :: ConInfo -> Int
conFailCount ci = if ciNewtype ci || length (ciAll ci) <= 1 then 0 else 1

desugarRecPat :: Tables -> SLoc -> QName -> [(SLoc, QName, Pat)] -> Pat
desugarRecPat tbl loc q binds =
  let cnm = showQName q
  in case lookupConInfo tbl cnm of
       Nothing -> dieLoc loc (strAppend "unknown constructor in pattern: " cnm)
       Just ci ->
         let fbinds = checkUniqueFieldBinds "record pattern" binds
             _ = map (\(fl, fn, _) ->
                        if conHasField ci fn then ()
                        else dieLoc fl (strConcat ["constructor '", unqualName cnm, "' has no field '", unqualName fn, "'"]))
                     fbinds
             findPat mf =
               case mf of
                 Nothing -> PWild loc
                 Just fn ->
                   let go [] = PWild loc
                       go ((_, f, p) : rs) = if strEq f fn then p else go rs
                   in go fbinds
         in PCon loc q (map findPat (ciFieldNames ci))

patFailPoints :: Tables -> Pat -> Int
patFailPoints tbl pat =
  case pat of
    PParen _ p          -> patFailPoints tbl p
    PAs _ _ p           -> patFailPoints tbl p
    PSig _ p _          -> patFailPoints tbl p
    PWild _             -> 0
    PVar _ _            -> 0
    PInt _ _            -> 1
    PBigInt _ _         -> 1
    PFloat _ _          -> 1
    PChar _ _           -> 1
    PStr _ _            -> 1
    PTuple _ ps         -> sum (map (patFailPoints tbl) ps)
    PList _ ps          -> length ps + 1 + sum (map (patFailPoints tbl) ps)
    PCon _ q ps ->
      let cf = case lookupConInfo tbl (showQName q) of
                 Just ci -> conFailCount ci
                 Nothing -> 1
      in cf + sum (map (patFailPoints tbl) ps)
    PRec loc q binds _ ->
      patFailPoints tbl (desugarRecPat tbl loc q binds)
    PInfix _ l q r ->
      let cf = case lookupConInfo tbl (showQName q) of
                 Just ci -> conFailCount ci
                 Nothing -> 1
      in cf + patFailPoints tbl l + patFailPoints tbl r
    PInfixChain _ _ _   -> 1

guardStmtFailPoints :: Tables -> Stmt -> Int
guardStmtFailPoints tbl (SBind _ p _) = patFailPoints tbl p
guardStmtFailPoints _   (SLet _ _)    = 0
guardStmtFailPoints _   (SExpr _ _)   = 1

failPoints :: Tables -> [Pat] -> Rhs -> Int
failPoints tbl ps (Rhs _ grhss _) =
  sum (map (patFailPoints tbl) ps) +
  sum (map (\(GuardedRhs _ gs _) -> sum (map (guardStmtFailPoints tbl) gs)) grhss)

expSizeUpTo :: Int -> Exp -> Int
expSizeUpTo limit e0 =
  let go acc (Exp _ _ nd) =
        if acc >= limit then acc
        else
          let acc1 = acc + 1
          in if acc1 >= limit then acc1
             else case nd of
               CVar _          -> acc1
               CGlobal _ _     -> acc1
               CCon _ _        -> acc1
               CLit _          -> acc1
               CChar _         -> acc1
               CStr _          -> acc1
               CTrap _         -> acc1
               CAnn _ e        -> go acc1 e
               CApp f args     -> goList (go acc1 f) args
               CLam _ _ _ b    -> go acc1 b
               CLet _ r b      -> go (go acc1 r) b
               CLetRec _ bs b  -> go (goList acc1 (map snd bs)) b
               CIf c t e       -> go (go (go acc1 c) t) e
               CCase s _ as md ->
                 let a1 = go acc1 s
                     a2 = goList a1 (map (\(_, _, b) -> b) as)
                 in case md of
                      Nothing -> a2
                      Just d  -> go a2 d
      goList acc []     = acc
      goList acc (e:es) = if acc >= limit then acc else goList (go acc e) es
  in go 0 e0

matchRows :: Tables -> LocalEnv -> SLoc -> [Str] -> [([Pat], Rhs)] -> FailAction -> ConvState -> (Exp, ConvState)
matchRows tbl _ _ _ [] tailFail st = runFail tbl tailFail st
matchRows tbl env loc xs ((ps, rhs) : rows) tailFail st =
  if null rows || failPoints tbl ps rhs <= 1
  then
    let nextFail = FailRows env loc xs rows tailFail
    in matchPats tbl env (zip xs ps) (BodyRhs loc rhs nextFail) nextFail st
  else
    let (failExp, st1) = matchRows tbl env loc xs rows tailFail st
    in if expSizeUpTo 41 failExp <= 40
       then
         let nextFail = FailRows env loc xs rows tailFail
         in matchPats tbl env (zip xs ps) (BodyRhs loc rhs nextFail) nextFail st1
       else
         let (jn,  st2) = freshLocal "$fail" st1
             (u,   st3) = freshLocal "$u" st2
             (uid, st4) = freshId st3
             (lam, st5) = mkExp loc (CLam loc uid [(u, tyUnit)] failExp) st4
             callFail   = FailCall loc jn
             (body, st6) = matchPats tbl env (zip xs ps) (BodyRhs loc rhs callFail) callFail st5
         in mkExp loc (CLet jn lam body) st6

desugarListPat :: SLoc -> [Pat] -> Pat
desugarListPat loc []     = PCon loc (QName Nothing "[]") []
desugarListPat loc (p:ps) = PCon loc (QName Nothing ":") [p, desugarListPat loc ps]

matchPats :: Tables -> LocalEnv -> [(Str, Pat)] -> MatchBody -> FailAction -> ConvState -> (Exp, ConvState)
matchPats tbl env [] body _ st = runMatchBody tbl env body st
matchPats tbl env ((x, pat) : rest) body failAct st =
  case pat of
    PParen _ p -> matchPats tbl env ((x, p) : rest) body failAct st
    PWild _    -> matchPats tbl env rest body failAct st
    PVar loc v ->
      let (v', st1)    = freshLocal v st
          (inner, st2) = matchPats tbl ((v, v') : env) rest body failAct st1
          (vx, st3)    = mkVar loc x st2
      in mkExp loc (CLet v' vx inner) st3
    PAs loc v p ->
      let (v', st1)    = freshLocal v st
          (inner, st2) = matchPats tbl ((v, v') : env) ((x, p) : rest) body failAct st1
          (vx, st3)    = mkVar loc x st2
      in mkExp loc (CLet v' vx inner) st3
    PSig loc p pty ->
      let (inner, st1) = matchPats tbl env ((x, p) : rest) body failAct st
          (vx, st2)    = mkVar loc x st1
          annTy        = expandTy loc (tblTypeEnv tbl) (ptypeToTy pty)
          (annE, st3)  = mkExp loc (CAnn annTy vx) st2
          (dum, st4)   = freshLocal "$psig" st3
      in mkExp loc (CLet dum annE inner) st4
    PTuple loc [] ->
      matchCon tbl env loc x "()" [] rest body failAct st
    PTuple loc ps ->
      matchCon tbl env loc x (tupleConName (length ps)) ps rest body failAct st
    PList loc ps ->
      matchPats tbl env ((x, desugarListPat loc ps) : rest) body failAct st
    PCon loc q argPats ->
      matchCon tbl env loc x (showQName q) argPats rest body failAct st
    PRec loc q binds _ ->
      matchPats tbl env ((x, desugarRecPat tbl loc q binds) : rest) body failAct st
    PInfix loc l q r ->
      matchCon tbl env loc x (showQName q) [l, r] rest body failAct st
    PInt loc n ->
      matchNumberPat tbl env loc x (EInt loc n) rest body failAct st
    PBigInt loc s ->
      matchNumberPat tbl env loc x (EBigInt loc s) rest body failAct st
    PFloat loc s ->
      matchNumberPat tbl env loc x (EFloat loc s) rest body failAct st
    PChar loc n ->
      matchNumberPat tbl env loc x (EChar loc n) rest body failAct st
    PStr loc s ->
      matchNumberPat tbl env loc x (EStr loc s) rest body failAct st
    PInfixChain loc _ _ ->
      dieLoc loc "internal error: unresolved pattern infix chain reached Desugar"

matchNumberPat :: Tables -> LocalEnv -> SLoc -> Str -> Expr -> [(Str, Pat)] -> MatchBody -> FailAction -> ConvState -> (Exp, ConvState)
matchNumberPat tbl env loc x literal rest body failAct st =
  let (litE, st1) = convExpr tbl env literal st
      (eqFn, st2) = convGlobal tbl loc "FastPrelude.==" st1
      (vx,   st3) = mkVar loc x st2
      (cmp,  st4) = mkExp loc (CApp eqFn [vx, litE]) st3
      (b,    st5) = freshLocal "$eq" st4
      (tBr,  st6) = matchPats tbl env rest body failAct st5
      (fBr,  st7) = runFail tbl failAct st6
      (vb,   st8) = mkVar loc b st7
      (ifE,  st9) = mkExp loc (CIf vb tBr fBr) st8
  in mkExp loc (CLet b cmp ifE) st9

matchCon :: Tables -> LocalEnv -> SLoc -> Str -> Str -> [Pat] -> [(Str, Pat)] -> MatchBody -> FailAction -> ConvState -> (Exp, ConvState)
matchCon tbl env loc x conName argPats rest body failAct st =
  case lookupConInfo tbl conName of
    Nothing -> dieLoc loc (strAppend "unknown constructor in pattern: " conName)
    Just ci ->
      if length argPats /= length (ciFields ci) then
        dieLoc loc (strAppend "constructor pattern arity mismatch: " conName)
      else
        let mkFields k s acc =
              if k >= length argPats then (reverse acc, s)
              else let (y, s1) = freshLocal (strAppend "$f" (showInt k)) s
                       (m, s2) = freshMeta s1
                   in mkFields (k + 1) s2 ((y, m) : acc)
            (ys, st1) = mkFields 0 st []
            (bodyE, st2) = matchPats tbl env (zip (map fst ys) argPats ++ rest) body failAct st1
            (mdef, st3) =
              if length (ciAll ci) == 1 then (Nothing, st2)
              else let (fE, sA) = runFail tbl failAct st2
                   in (Just fE, sA)
            (sx, st4) = mkVar loc x st3
            (x', st5) = freshLocal "$sc" st4
        in mkExp loc (CCase sx x' [(ciName ci, ys, bodyE)] mdef) st5

convRhs :: Tables -> LocalEnv -> SLoc -> Rhs -> FailAction -> ConvState -> (Exp, ConvState)
convRhs tbl env loc (Rhs _ grhss wheres) failAct st =
  convBinds tbl env wheres (BCGuards loc grhss failAct) st

convGuardRhss :: Tables -> LocalEnv -> SLoc -> [GuardedRhs] -> FailAction -> ConvState -> (Exp, ConvState)
convGuardRhss tbl _ _ [] failAct st = runFail tbl failAct st
convGuardRhss tbl env loc (GuardedRhs gloc stmts rhs : rest) failAct st =
  let nextFail = FailGuards env loc rest failAct
  in convGuardStmts tbl env gloc stmts rhs nextFail st

convGuardStmts :: Tables -> LocalEnv -> SLoc -> [Stmt] -> Expr -> FailAction -> ConvState -> (Exp, ConvState)
convGuardStmts tbl env _ [] rhs _ st = convExpr tbl env rhs st
convGuardStmts tbl env loc (s : rest) rhs nextFail st =
  case s of
    SExpr gloc c ->
      let (cc, st1) = convExpr tbl env c st
          (tE, st2) = convGuardStmts tbl env loc rest rhs nextFail st1
          (fE, st3) = runFail tbl nextFail st2
      in mkExp gloc (CIf cc tE fE) st3
    SLet gloc ds ->
      convBinds tbl env ds (BCGuardStmts gloc rest rhs nextFail) st
    SBind gloc p e ->
      let (ce, st1) = convExpr tbl env e st
          (v, st2)  = freshLocal "$gd" st1
          (matched, st3) = matchPats tbl env [(v, p)] (BodyGuardStmts loc rest rhs nextFail) nextFail st2
      in mkExp gloc (CLet v ce matched) st3

-- =========================================================================
-- Core AST Utilities: Free Vars, Type Substitution, Pretty Printing
-- =========================================================================

freeVarsExp :: Exp -> [Str]
freeVarsExp e0 =
  let go (Exp _ _ nd) bound acc =
        case nd of
          CVar x -> if smMember x bound then acc else x : acc
          CLocalInst x _ -> if smMember x bound then acc else x : acc
          CGlobal _ _ -> acc
          CCon _ _    -> acc
          CLit _      -> acc
          CChar _     -> acc
          CStr _      -> acc
          CTrap _     -> acc
          CAnn _ e    -> go e bound acc
          CAnnPoly _ _ _ e -> go e bound acc
          CApp f as   -> foldl (\a x -> go x bound a) (go f bound acc) as
          CLam _ _ ps b ->
            let bound1 = foldl (\m (p, _) -> smInsert p () m) bound ps
            in go b bound1 acc
          CLet x r b ->
            let acc1 = go r bound acc
            in go b (smInsert x () bound) acc1
          CLetPoly _ x _ r b ->
            let acc1 = go r bound acc
            in go b (smInsert x () bound) acc1
          CLetRec _ bs b ->
            let bound1 = foldl (\m (f, _) -> smInsert f () m) bound bs
                acc1 = foldl (\a (_, e) -> go e bound1 a) acc bs
            in go b bound1 acc1
          CLetRecPoly _ bs b ->
            let bound1 = foldl (\m (f, _, _) -> smInsert f () m) bound bs
                acc1 = foldl (\a (_, _, e) -> go e bound1 a) acc bs
            in go b bound1 acc1
          CIf c t e -> go e bound (go t bound (go c bound acc))
          CCase s x alts md ->
            let acc1 = go s bound acc
                boundS = smInsert x () bound
                acc2 = foldl (\a (_, fs, b) ->
                                let bF = foldl (\m (fn, _) -> smInsert fn () m) boundS fs
                                in go b bF a)
                             acc1 alts
            in case md of
                 Nothing -> acc2
                 Just d  -> go d boundS acc2
  in nubStr (reverse (go e0 smEmpty []))

substTysExp :: [(Str, Ty)] -> Exp -> Exp
substTysExp [] e = e
substTysExp s  e0 =
  let dropTvs tvs sub = filter (\(v, _) -> not (elemStr v tvs)) sub
      go sub (Exp ty loc nd) = Exp (substTy sub ty) loc (goN sub nd)
      goN sub nd =
        case nd of
          CVar x        -> CVar x
          CLocalInst x ts -> CLocalInst x (map (substTy sub) ts)
          CGlobal g ts  -> CGlobal g (map (substTy sub) ts)
          CCon c ts     -> CCon c (map (substTy sub) ts)
          CLit n        -> CLit n
          CChar n       -> CChar n
          CStr str      -> CStr str
          CApp f as     -> CApp (go sub f) (map (go sub) as)
          CLam l u ps b -> CLam l u (map (\(p, t) -> (p, substTy sub t)) ps) (go sub b)
          CLet x a b    -> CLet x (go sub a) (go sub b)
          CLetPoly u x tvs a b ->
            let subR = dropTvs tvs sub
            in CLetPoly u x tvs (if null subR then a else go subR a) (go sub b)
          CLetRec u bs b -> CLetRec u (map (\(f, e) -> (f, go sub e)) bs) (go sub b)
          CLetRecPoly u bs b ->
            let goB (f, tvs, e) =
                  let subR = dropTvs tvs sub
                  in (f, tvs, if null subR then e else go subR e)
            in CLetRecPoly u (map goB bs) (go sub b)
          CIf c t e     -> CIf (go sub c) (go sub t) (go sub e)
          CCase sc x alts md ->
            CCase (go sub sc) x
              (map (\(c, fs, b) -> (c, map (\(f, ft) -> (f, substTy sub ft)) fs, go sub b)) alts)
              (case md of { Nothing -> Nothing; Just d -> Just (go sub d) })
          CTrap m       -> CTrap m
          CAnn t e      -> CAnn (substTy sub t) (go sub e)
          CAnnPoly tvs ctx t e ->
            let subR = dropTvs tvs sub
            in CAnnPoly tvs (map (substPred subR) ctx) (substTy subR t) (go subR e)
  in go s e0

showCoreExp :: Exp -> Str
showCoreExp (Exp ty _ nd) =
  let s =
        case nd of
          CVar x         -> x
          CLocalInst x ts -> strConcat [x, "@[", strJoin "," (map showTy ts), "]"]
          CGlobal g []   -> g
          CGlobal g ts   -> strConcat [g, "@[", strJoin "," (map showTy ts), "]"]
          CCon c []      -> c
          CCon c ts      -> strConcat [c, "@[", strJoin "," (map showTy ts), "]"]
          CLit n         -> showInt n
          CChar n        -> strConcat ["#", showInt n]
          CStr str       -> strConcat ["\"", str, "\""]
          CApp f as      -> strConcat ["(", showCoreExp f, strConcat (map (\a -> strAppend " " (showCoreExp a)) as), ")"]
          CLam _ u ps b  ->
            strConcat ["(\\#", showInt u, " ",
                       strJoin " " (map (\(p, t) -> strConcat ["(", p, ":", showTy t, ")"]) ps),
                       " -> ", showCoreExp b, ")"]
          CLet x e b     -> strConcat ["(let ", x, " = ", showCoreExp e, " in ", showCoreExp b, ")"]
          CLetPoly _ x tvs e b ->
            strConcat ["(letpoly ", x, " [", strJoin "," tvs, "] = ", showCoreExp e, " in ", showCoreExp b, ")"]
          CLetRec u bs b ->
            strConcat ["(letrec#", showInt u, " { ",
                       strJoin "; " (map (\(f, e) -> strConcat [f, " = ", showCoreExp e]) bs),
                       " } in ", showCoreExp b, ")"]
          CLetRecPoly u bs b ->
            strConcat ["(letrecpoly#", showInt u, " { ",
                       strJoin "; " (map (\(f, tvs, e) -> strConcat [f, "[", strJoin "," tvs, "] = ", showCoreExp e]) bs),
                       " } in ", showCoreExp b, ")"]
          CIf c t e      -> strConcat ["(if ", showCoreExp c, " then ", showCoreExp t, " else ", showCoreExp e, ")"]
          CCase sc x alts md ->
            strConcat ["(case ", showCoreExp sc, " as ", x, " of { ",
                       strJoin "; " (map (\(c, fs, b) ->
                                            strConcat [c, strConcat (map (\(f, _) -> strAppend " " f) fs),
                                                       " -> ", showCoreExp b]) alts),
                       case md of { Nothing -> ""; Just d -> strAppend "; _ -> " (showCoreExp d) },
                       " })"]
          CTrap m        -> strConcat ["<trap: ", m, ">"]
          CAnn t e       -> strConcat ["(", showCoreExp e, " :: ", showTy t, ")"]
          CAnnPoly tvs _ t e -> strConcat ["(", showCoreExp e, " :: forall ", strJoin " " tvs, ". ", showTy t, ")"]
  in strConcat ["(", s, " : ", showTy ty, ")"]

-- =========================================================================
-- Pattern Exhaustiveness & Redundancy Warnings (-Wall)
-- =========================================================================

data WPat
  = WWild
  | WCon Str [WPat]
  | WLit Str

normWPat :: Tables -> Pat -> WPat
normWPat tbl pat =
  case pat of
    PWild _             -> WWild
    PVar _ _            -> WWild
    PParen _ p          -> normWPat tbl p
    PAs _ _ p           -> normWPat tbl p
    PSig _ p _          -> normWPat tbl p
    PInt _ n            -> WLit (showInt n)
    PBigInt _ s         -> WLit s
    PFloat _ s          -> WLit s
    PChar _ n           -> WLit (strConcat ["#", showInt n])
    PStr _ s            -> WLit (strConcat ["\"", s, "\""])
    PTuple _ []         -> WCon "()" []
    PTuple _ ps         -> WCon (tupleConName (length ps)) (map (normWPat tbl) ps)
    PList loc ps        -> normWPat tbl (desugarListPat loc ps)
    PCon _ q ps         -> WCon (showQName q) (map (normWPat tbl) ps)
    PRec loc q bs _     -> normWPat tbl (desugarRecPat tbl loc q bs)
    PInfix _ l q r      -> WCon (showQName q) [normWPat tbl l, normWPat tbl r]
    PInfixChain _ _ _   -> WWild

isUncondGuard :: [Stmt] -> Bool
isUncondGuard [] = True
isUncondGuard [SExpr _ (EVar _ q)] = strEq (showQName q) "FastPrelude.otherwise"
isUncondGuard [SExpr _ (ECon _ q)] = strEq (showQName q) "True"
isUncondGuard _ = False

rhsIsUncond :: Rhs -> Bool
rhsIsUncond (Rhs _ grhss _) = any (\(GuardedRhs _ gs _) -> isUncondGuard gs) grhss

conArityW :: Tables -> Str -> Int
conArityW tbl c =
  case lookupConInfo tbl c of
    Just ci -> length (ciFields ci)
    Nothing -> 0

specMatW :: Str -> Int -> [[WPat]] -> [[WPat]]
specMatW c ar mat =
  let go [] = []
      go ((WCon c' ps : rs) : rows) =
        if strEq c c' then (ps ++ rs) : go rows else go rows
      go ((WWild : rs) : rows) =
        (replicate ar WWild ++ rs) : go rows
      go (_ : rows) = go rows
  in go mat

specLitMatW :: Str -> [[WPat]] -> [[WPat]]
specLitMatW l mat =
  let go [] = []
      go ((WLit l' : rs) : rows) = if strEq l l' then rs : go rows else go rows
      go ((WWild : rs) : rows)   = rs : go rows
      go (_ : rows)              = go rows
  in go mat

defMatW :: [[WPat]] -> [[WPat]]
defMatW mat =
  let go [] = []
      go ((WWild : rs) : rows) = rs : go rows
      go (_ : rows)            = go rows
  in go mat

col0InfoW :: Tables -> [[WPat]] -> ([Str], Maybe [Str], Bool)
col0InfoW tbl mat =
  let step (cs, hasL) row =
        case row of
          (WCon c _ : _) -> (if elemStr c cs then cs else c : cs, hasL)
          (WLit _ : _)   -> (cs, True)
          _              -> (cs, hasL)
      (presentRev, hasLit) = foldl step ([], False) mat
      present = reverse presentRev
      mAll = case present of
               (c0 : _) ->
                 case lookupConInfo tbl c0 of
                   Just ci -> Just (ciAll ci)
                   Nothing -> Nothing
               [] -> Nothing
  in (present, mAll, hasLit)

usefulW :: Tables -> [[WPat]] -> [WPat] -> Bool
usefulW _ mat [] = null mat
usefulW tbl mat (WCon c ps : qs) = usefulW tbl (specMatW c (length ps) mat) (ps ++ qs)
usefulW tbl mat (WLit l : qs)    = usefulW tbl (specLitMatW l mat) qs
usefulW tbl mat (WWild : qs) =
  let (present, mAll, hasLit) = col0InfoW tbl mat
  in case (hasLit, mAll) of
       (False, Just allCons) ->
         if not (null allCons) && all (\c -> elemStr c present) allCons then
           any (\c -> let ar = conArityW tbl c in usefulW tbl (specMatW c ar mat) (replicate ar WWild ++ qs)) allCons
         else
           usefulW tbl (defMatW mat) qs
       _ -> usefulW tbl (defMatW mat) qs

fmtWitnessCon :: Str -> [Str] -> Str
fmtWitnessCon c args =
  if strEq c "()" then "()"
  else if strEq c "[]" then "[]"
  else if strEq c ":" then
    case args of
      [a, b] -> strConcat ["(", a, ":", b, ")"]
      _      -> "(_:_)"
  else case getTupleArity c of
         Just _ -> strConcat ["(", strJoin ", " args, ")"]
         Nothing ->
           let bn = unqualName c
           in if null args then bn
              else strConcat ["(", bn, " ", strJoin " " args, ")"]

missingWitnessW :: Tables -> [[WPat]] -> Int -> Maybe [Str]
missingWitnessW _ mat nCols | nCols <= 0 = if null mat then Just [] else Nothing
missingWitnessW tbl mat nCols =
  let (present, mAll, hasLit) = col0InfoW tbl mat
      tryCons [] = Nothing
      tryCons (c : cs) =
        let ar = conArityW tbl c
        in case missingWitnessW tbl (specMatW c ar mat) (ar + nCols - 1) of
             Just ws -> Just (fmtWitnessCon c (take ar ws) : drop ar ws)
             Nothing -> tryCons cs
  in case (hasLit, mAll) of
       (False, Just allCons) ->
         if null allCons then Nothing
         else if all (\c -> elemStr c present) allCons then tryCons allCons
         else
           case missingWitnessW tbl (defMatW mat) (nCols - 1) of
             Nothing -> Nothing
             Just rest ->
               let cMiss = head (filter (\c -> not (elemStr c present)) allCons)
                   ar = conArityW tbl cMiss
               in Just (fmtWitnessCon cMiss (replicate ar "_") : rest)
       _ ->
         case missingWitnessW tbl (defMatW mat) (nCols - 1) of
           Nothing   -> Nothing
           Just rest -> Just ("_" : rest)

-- For an indexed outer pattern, the Core checker has already validated
-- every reachable failure edge. The erased matrix cannot recover those
-- equalities. Still run usefulness and ordinary pattern diagnostics.
type WarningTables = (Tables,StrMap [Str])

checkPatMatrix :: WarningTables -> SLoc -> Str -> [(SLoc, [Pat], Bool)] -> [Str]
checkPatMatrix _ _ _ [] = []
checkPatMatrix (tbl,families) loc ctx rows =
  let nCols = case rows of { ((_, ps, _) : _) -> length ps; [] -> 0 }
      step (cov, ws) (rloc, ps, uncond) =
        let wps = map (normWPat tbl) ps
            ws1 = if length ps == nCols && not (usefulW tbl cov wps)
                  then strConcat [showLoc rloc, ": warning: overlapping/redundant pattern in ", ctx] : ws
                  else ws
            cov1 = if uncond && length ps == nCols then cov ++ [wps] else cov
        in (cov1, ws1)
      (covered, revWarns) = foldl step ([], []) rows
      checkedIndex = case rows of
        (_,p:_,_):_ -> case normWPat tbl p of
          WCon name _ -> case lookupConInfo tbl name of
            Just ci -> smMember (ciType ci) families
            Nothing -> False
          _ -> False
        _ -> False
      exWarn =
        if nCols <= 0 || checkedIndex then []
        else case missingWitnessW tbl covered nCols of
               Nothing -> []
               Just miss ->
                 [strConcat [showLoc loc, ": warning: non-exhaustive pattern match in ", ctx,
                             " (missing: ", strJoin " " miss, ")"]]
  in reverse revWarns ++ exWarn

warnDecls :: WarningTables -> [Decl] -> [Str]
warnDecls tbl ds0 =
  let go [] acc = acc
      go (d : rs) acc =
        case d of
          DEqn loc nm _ _ ->
            let (same, others) = partSame nm rs [] []
                eqns = d : same
                rows = map (\(DEqn el _ ps rhs) -> (el, ps, rhsIsUncond rhs)) eqns
                w1 = checkPatMatrix tbl loc (strAppend "function " (unqualName nm)) rows
                w2 = concatMap (\(DEqn _ _ _ rhs) -> warnRhs tbl rhs) eqns
            in go others (acc ++ w1 ++ w2)
          DPatBind _ _ rhs -> go rs (acc ++ warnRhs tbl rhs)
          DInstance _ _ _ _ ms -> go rs (acc ++ warnDecls tbl ms)
          DClass _ _ _ _ _ ms -> go rs (acc ++ warnDecls tbl ms)
          _ -> go rs acc
      partSame _ [] s o = (reverse s, reverse o)
      partSame nm (x@(DEqn _ nm2 _ _) : rs) s o =
        if strEq nm nm2 then partSame nm rs (x : s) o else partSame nm rs s (x : o)
      partSame nm (x : rs) s o = partSame nm rs s (x : o)
  in go ds0 []

warnRhs :: WarningTables -> Rhs -> [Str]
warnRhs tbl (Rhs _ grhss whs) =
  concatMap (warnGuardedRhs tbl) grhss ++ warnDecls tbl whs

warnGuardedRhs :: WarningTables -> GuardedRhs -> [Str]
warnGuardedRhs tbl (GuardedRhs _ stmts body) =
  concatMap (warnStmt tbl) stmts ++ warnExpr tbl body

warnStmt :: WarningTables -> Stmt -> [Str]
warnStmt tbl (SBind _ _ e) = warnExpr tbl e
warnStmt tbl (SLet _ ds)   = warnDecls tbl ds
warnStmt tbl (SExpr _ e)   = warnExpr tbl e

warnExpr :: WarningTables -> Expr -> [Str]
warnExpr tbl expr =
  case expr of
    EApp _ f a            -> warnExpr tbl f ++ warnExpr tbl a
    ELam _ _ b            -> warnExpr tbl b
    ELet _ ds b           -> warnDecls tbl ds ++ warnExpr tbl b
    EIf _ c t e           -> warnExpr tbl c ++ warnExpr tbl t ++ warnExpr tbl e
    EMultiIf _ gs         -> concatMap (warnGuardedRhs tbl) gs
    ECase loc s alts ->
      let wScrut = warnExpr tbl s
          rows = map (\(Alt al p gs _) -> (al, [p], any (\(GuardedRhs _ stmts _) -> isUncondGuard stmts) gs)) alts
          wMat = if null alts then [] else checkPatMatrix tbl loc "case expression" rows
          wAlts = concatMap (\(Alt _ _ gs whs) -> concatMap (warnGuardedRhs tbl) gs ++ warnDecls tbl whs) alts
      in wScrut ++ wMat ++ wAlts
    EDo _ stmts           -> concatMap (warnStmt tbl) stmts
    ETuple _ es           -> concatMap (warnExpr tbl) es
    EList _ es            -> concatMap (warnExpr tbl) es
    EListComp _ e qs      -> warnExpr tbl e ++ concatMap (warnStmt tbl) qs
    EEnumFromTo _ a b     -> warnExpr tbl a ++ warnExpr tbl b
    EEnumFromThenTo _ a b c -> warnExpr tbl a ++ warnExpr tbl b ++ warnExpr tbl c
    ENeg _ e              -> warnExpr tbl e
    ESectL _ e _          -> warnExpr tbl e
    ESectR _ _ e          -> warnExpr tbl e
    ESig _ e _            -> warnExpr tbl e
    ETypeApp _ e _        -> warnExpr tbl e
    EParen _ e            -> warnExpr tbl e
    ERecCon _ _ fs _      -> concatMap (\(_, _, e) -> warnExpr tbl e) fs
    ERecUpd _ e fs        -> warnExpr tbl e ++ concatMap (\(_, _, v) -> warnExpr tbl v) fs
    _                     -> []

checkPatternWarnings :: WarningTables -> Str -> [Module] -> [Str]
checkPatternWarnings tbl mainMod mods =
  let checkMod (Module _ mname _ _ decls) =
        if strEq mname "FastPrelude" && not (strEq mainMod "FastPrelude") then []
        else warnDecls tbl decls
  in concatMap checkMod mods
