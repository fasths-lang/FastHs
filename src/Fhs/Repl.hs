module Fhs.Repl where
import Fhs.Util
import Fhs.Static (staticEnvironment, staticKind, normalizeStatic)
import Fhs.StrMap
import Fhs.IntMap
import Fhs.Lexer
import Fhs.Syntax
import Fhs.Parser
import Fhs.Rename
import Fhs.Types
import Fhs.Classes
import Fhs.Desugar
import Fhs.Infer
import Fhs.Dependent (Families, usesIndices, signatureD, enumKinds)

-- =========================================================================
-- Pretty-Printing for fhsi (:type, :kind, :info, :browse)
-- =========================================================================

stripCommonPrefix :: Str -> Str
stripCommonPrefix s =
  if strStartsWith "FastPrelude." s then strDrop 12 s
  else if strStartsWith "FhsiSession." s then strDrop 12 s
  else if strStartsWith "Prelude." s then strDrop 8 s
  else s

prettyVarName :: Int -> Str
prettyVarName idx =
  let base = chr (ord 'a' + (idx `rem` 26))
      q    = idx `quot` 26
  in if q == 0 then strFromChars [base]
     else strAppend (strFromChars [base]) (showInt q)

pickPrefName :: Str -> [Str] -> Str
pickPrefName base used =
  if not (elemStr base used) then base
  else
    let go k =
          let cand = strAppend base (showInt k)
          in if elemStr cand used then go (k + 1) else cand
    in go 1

isHktHeadInTy :: Str -> Ty -> Bool
isHktHeadInTy v (TApp (TVar u) _) = strEq u v
isHktHeadInTy v (TApp a b)        = isHktHeadInTy v a || isHktHeadInTy v b
isHktHeadInTy v (TFun a b)        = isHktHeadInTy v a || isHktHeadInTy v b
isHktHeadInTy v (TCon _ ts)       = any (isHktHeadInTy v) ts
isHktHeadInTy _ _                 = False

preferredVarPrefix :: [Pred] -> Ty -> Str -> Maybe Str
preferredVarPrefix ctx ty v =
  let clsBase c = qnameBase (splitCanonQName c)
      classesFor =
        concatMap (\(IsIn c ts) ->
                     if any (\t -> case t of { TVar u -> strEq u v; _ -> False }) ts
                     then [clsBase c] else []) ctx
      hasAny cs = any (\c -> elemStr c classesFor) cs
  in if hasAny ["Monad", "MonadFail", "MonadPlus", "MonadFix", "MonadIO", "MonadZip",
                "MonadState", "MonadReader", "MonadError", "MonadCont"] then Just "m"
     else if hasAny ["Traversable", "Foldable"] then Just "t"
     else if hasAny ["Functor", "Applicative", "Alternative", "Contravariant"] then Just "f"
     else if hasAny ["Bifunctor", "Bifoldable", "Bitraversable"] then Just "p"
     else if isHktHeadInTy v ty || any (\(IsIn _ ts) -> any (isHktHeadInTy v) ts) ctx then Just "f"
     else Nothing

buildVarRenameFor :: [Pred] -> Ty -> [Str] -> [(Str, Str)]
buildVarRenameFor ctx ty tvs =
  let used0 = filter (\v -> not (strStartsWith "$" v || strStartsWith "_" v)) tvs
      -- Assign preferred role-based names (m, f, t, p) first so generic a/b/c never steal them.
      assignPref [] used acc = (used, acc)
      assignPref (v:vs) used acc =
        if strStartsWith "$" v || strStartsWith "_" v then
          case preferredVarPrefix ctx ty v of
            Just pfx ->
              let nm = pickPrefName pfx used
              in assignPref vs (nm : used) ((v, nm) : acc)
            Nothing -> assignPref vs used acc
        else assignPref vs used ((v, v) : acc)
      (used1, prefMap) = assignPref tvs used0 []
      nextFree i used =
        let cand = prettyVarName i
        in if elemStr cand used then nextFree (i + 1) used else (cand, i + 1)
      assignRest [] _ _ acc = reverse acc
      assignRest (v:vs) i used acc =
        case lookupStr v prefMap of
          Just nm -> assignRest vs i used ((v, nm) : acc)
          Nothing ->
            let (nm, i1) = nextFree i used
            in assignRest vs i1 (nm : used) ((v, nm) : acc)
  in assignRest tvs 0 used1 []

buildVarRename :: [Str] -> [(Str, Str)]
buildVarRename tvs = buildVarRenameFor [] tyUnit tvs

renameVarWith :: [(Str, Str)] -> Str -> Str
renameVarWith mp v =
  case lookupStr v mp of
    Just r  -> r
    Nothing -> v

prettyTyPrec :: [(Str, Str)] -> Int -> Ty -> Str
prettyTyPrec vm prec ty =
  let wrap p s = if prec > p then strConcat ["(", s, ")"] else s
  in case ty of
       TVar v -> renameVarWith vm v
       TMeta n -> strAppend "?t" (showInt n)
       TFun a b ->
         wrap 0 (strConcat [prettyTyPrec vm 1 a, " -> ", prettyTyPrec vm 0 b])
       TApp a b ->
         wrap 1 (strConcat [prettyTyPrec vm 1 a, " ", prettyTyPrec vm 2 b])
       TCon "$Effect" [row, a] ->
         wrap 1 (strConcat ["Effect ", prettyTyPrec vm 2 row, " ", prettyTyPrec vm 2 a])
       TCon "$NamedRow" [TCon nm [], _] -> stripCommonPrefix nm
       TCon "$Row" members ->
         let member (TCon name []) = if strStartsWith "$" name then strDrop 1 name else stripCommonPrefix name
             member t = prettyTyPrec vm 0 t
         in strConcat ["[", strJoin ", " (map member members), "]"]
       TCon c args ->
         if strEq c "[]" && length args == 1 then
           strConcat ["[", prettyTyPrec vm 0 (head args), "]"]
         else if strEq c "()" && null args then
           "()"
         else if strEq c "->" && length args == 2 then
           wrap 0 (strConcat [prettyTyPrec vm 1 (head args), " -> ", prettyTyPrec vm 0 (nth args 1)])
         else
           case getTupleArity c of
             Just n | n == length args && n >= 2 ->
               strConcat ["(", strJoin ", " (map (prettyTyPrec vm 0) args), ")"]
             _ ->
               let cn = stripCommonPrefix c
               in if null args then cn
                  else wrap 1 (strConcat [cn, " ", strJoin " " (map (prettyTyPrec vm 2) args)])

prettyTy :: Ty -> Str
prettyTy ty =
  let vm = buildVarRename (freeTyVarsTy ty)
  in prettyTyPrec vm 0 ty

prettyPredWith :: [(Str, Str)] -> Pred -> Str
prettyPredWith vm (IsIn cls tys) =
  if strEq cls "~" then
    case tys of
      [a, b] -> strConcat [prettyTyPrec vm 1 a, " ~ ", prettyTyPrec vm 1 b]
      _      -> strConcat ["(~) ", strJoin " " (map (prettyTyPrec vm 2) tys)]
  else if strEq cls "$Subset" then
    case tys of
      [a, b] -> strConcat ["Subset ", prettyTyPrec vm 2 a, " ", prettyTyPrec vm 2 b]
      _      -> strConcat ["Subset ", strJoin " " (map (prettyTyPrec vm 2) tys)]
  else if strEq cls "$Has" || strEq cls "$Lacks" then
    case tys of
      [TCon lbl [], r] -> strConcat [strDrop 1 cls, " ", strDrop 1 lbl, " ", prettyTyPrec vm 2 r]
      _                -> strConcat [strDrop 1 cls, " ", strJoin " " (map (prettyTyPrec vm 2) tys)]
  else
    strConcat [stripCommonPrefix cls, " ", strJoin " " (map (prettyTyPrec vm 2) tys)]

prettyScheme :: Scheme -> Str
prettyScheme (Scheme tvs ctx ty) =
  let allVs = nubStr (freeTyVarsTy ty ++ tvs ++ concatMap freeTyVarsPred ctx)
      vm = buildVarRenameFor ctx ty allVs
      body = prettyTyPrec vm 0 ty
  in case ctx of
       []  -> body
       [p] -> strConcat [prettyPredWith vm p, " => ", body]
       ps  -> strConcat ["(", strJoin ", " (map (prettyPredWith vm) ps), ") => ", body]

prettyKindPrec :: Int -> Kind -> Str
prettyKindPrec _ KStar = "*"
prettyKindPrec _ KRow = "Row"
prettyKindPrec _ (KMeta n) = strAppend "?k" (showInt n)
prettyKindPrec prec (KArr a b) =
  let s = strConcat [prettyKindPrec 1 a, " -> ", prettyKindPrec 0 b]
  in if prec > 0 then strConcat ["(", s, ")"] else s

prettyKind :: Kind -> Str
prettyKind k = prettyKindPrec 0 k

prettyClassKind :: [Kind] -> Str
prettyClassKind [] = "Constraint"
prettyClassKind (k:ks) = strConcat [prettyKindPrec 1 k, " -> ", prettyClassKind ks]

-- =========================================================================
-- Interactive Defaulting & Evaluation Wrapper Synthesis (--repl-eval)
-- =========================================================================

isHigherKindedVar :: Str -> [Pred] -> Ty -> Bool
isHigherKindedVar v ctx ty =
  let inTy (TApp (TVar u) _) = strEq u v
      inTy (TApp a b)        = inTy a || inTy b
      inTy (TFun a b)        = inTy a || inTy b
      inTy (TCon _ ts)       = any inTy ts
      inTy _                 = False
      isHktCls c =
        strEq c "FastPrelude.Monad" || strEq c "FastPrelude.Applicative" ||
        strEq c "FastPrelude.Functor" || strEq c "FastPrelude.MonadFail" ||
        strEq c "FastPrelude.Alternative" || strEq c "FastPrelude.MonadPlus"
      inPred (IsIn c ts) =
        (isHktCls c && any (\t -> case t of { TVar u -> strEq u v; _ -> False }) ts) ||
        any inTy ts
  in inTy ty || any inPred ctx

isFoldableCls :: Str -> [Pred] -> Bool
isFoldableCls v ctx =
  any (\(IsIn c ts) ->
         (strEq c "FastPrelude.Foldable" || strEq c "FastPrelude.Traversable") &&
         any (\t -> case t of { TVar u -> strEq u v; _ -> False }) ts) ctx

chooseInteractiveDefault :: [Pred] -> Ty -> Str -> Ty
chooseInteractiveDefault ctx ty v =
  let classesFor =
        concatMap (\(IsIn c ts) ->
                     if any (\t -> case t of { TVar u -> strEq u v; _ -> False }) ts
                     then [c] else []) ctx
      hasAny cs = any (\c -> elemStr c classesFor) cs
  in if isHigherKindedVar v ctx ty then TCon "FastPrelude.IO" []
     else if isFoldableCls v ctx then TCon "[]" []
     else if hasAny ["FastPrelude.Fractional", "FastPrelude.Floating", "FastPrelude.RealFrac", "FastPrelude.RealFloat"] then
       TCon "Double" []
     else if hasAny ["FastPrelude.Bounded", "Data.Bits.Bits", "Foreign.Storable.Storable"] then
       tyInt
     else if hasAny ["FastPrelude.Num", "FastPrelude.Integral", "FastPrelude.Real", "FastPrelude.Enum", "Data.Ix.Ix"] then
       TCon "FastPrelude.Integer" []
     else tyUnit

isIOTy :: TypeEnv -> Ty -> Maybe Ty
isIOTy te ty =
  case expandTy noLoc te ty of
    TCon c [a] | strEq c "FastPrelude.IO" -> Just a
    _ -> Nothing

prepareReplEval :: Int -> Str -> CoreProg -> (CoreProg, Str)
prepareReplEval regionCap mainMod cprog@(CoreProg tbl gs nextId sigs) =
  let exprId = qualName mainMod "_fhsi_expr_"
      mainId = qualName mainMod "_fhsi_main_"
      te = tblTypeEnv tbl
      ce = tblClasses tbl
  in case lookupGlobalCore cprog exprId of
       Nothing -> die "fhsi internal error: missing _fhsi_expr_"
       Just (sc@(Scheme tvs ctx ty), _) ->
         let defSub = map (\v -> (v, chooseInteractiveDefault ctx ty v)) tvs
             tyArgs = map snd defSub
             tyC    = expandTy noLoc te (substTy defSub ty)
             ctxC   = map (substPred defSub) ctx
             _      = map (\p -> if hasInstance ce p then ()
                                 else die (strConcat ["No instance for (", prettyPredWith [] p,
                                                      ") arising from interactive evaluation\n  Expression has type: ",
                                                      prettyScheme sc])) ctxC
             ioUnitTy = TCon "FastPrelude.IO" [tyUnit]
             exprCall = Exp tyC noLoc (CGlobal exprId tyArgs)
             (actExp, modeStr) =
               case isIOTy te tyC of
                 Just innerTy0 ->
                   let innerTy = expandTy noLoc te innerTy0
                   in if tyEq innerTy tyUnit then
                        (exprCall, "io")
                      else if hasInstance ce (IsIn "FastPrelude.Show" [innerTy]) then
                        let printG = Exp (TFun innerTy ioUnitTy) noLoc (CGlobal "FastPrelude.print" [innerTy])
                            bindG  = Exp (TFun tyC (TFun (TFun innerTy ioUnitTy) ioUnitTy)) noLoc
                                         (CGlobal "FastPrelude.>>=" [TCon "FastPrelude.IO" [], innerTy, tyUnit])
                        in (Exp ioUnitTy noLoc (CApp bindG [exprCall, printG]), "io")
                      else
                        let retG   = Exp (TFun tyUnit ioUnitTy) noLoc
                                         (CGlobal "FastPrelude.return" [TCon "FastPrelude.IO" [], tyUnit])
                            retU   = Exp ioUnitTy noLoc (CApp retG [Exp tyUnit noLoc (CCon "()" [])])
                            seqG   = Exp (TFun tyC (TFun ioUnitTy ioUnitTy)) noLoc
                                         (CGlobal "FastPrelude.>>" [TCon "FastPrelude.IO" [], innerTy, tyUnit])
                        in (Exp ioUnitTy noLoc (CApp seqG [exprCall, retU]), "io")
                 Nothing ->
                   if hasInstance ce (IsIn "FastPrelude.Show" [tyC]) then
                     let printG = Exp (TFun tyC ioUnitTy) noLoc (CGlobal "FastPrelude.print" [tyC])
                     in (Exp ioUnitTy noLoc (CApp printG [exprCall]), "pure")
                   else
                     die (strConcat ["No instance for (Show ", prettyTy tyC,
                                     ") arising from interactive print\n  Expression has type: ",
                                     prettyScheme sc])
             capE   = Exp tyInt noLoc (CLit regionCap)
             wrG    = Exp (TFun tyInt (TFun ioUnitTy ioUnitTy)) noLoc (CGlobal "FastPrelude.withRegion" [tyUnit])
             mainE  = Exp ioUnitTy noLoc (CApp wrG [capE, actExp])
             mainSc = Scheme [] [] ioUnitTy
             tbl1   = insertSig mainId mainSc tbl
             gs1    = smInsert mainId (mainSc, mainE) gs
         in (CoreProg tbl1 gs1 nextId sigs, modeStr)

-- =========================================================================
-- :type Query (--repl-type)
-- =========================================================================

runReplType :: Str -> Str -> CoreProg -> IO ()
runReplType label mainMod cprog =
  let exprId = qualName mainMod "_fhsi_expr_"
  in case cpEffectSig cprog exprId of
       Nothing -> die "fhsi internal error: missing _fhsi_expr_"
       Just sc -> putStrLn (strConcat [label, " :: ", prettyScheme sc])

-- =========================================================================
-- :kind Query (--repl-kind)
-- =========================================================================

trimStr :: Str -> Str
trimStr s =
  let n = strLen s
      skipL i = if i < n && isSpace (strAt s i) then skipL (i + 1) else i
      skipR i = if i > 0 && isSpace (strAt s (i - 1)) then skipR (i - 1) else i
      a = skipL 0
      b = skipR n
  in if a >= b then "" else strSlice s a (b - a)

stripParensOnce :: Str -> Str
stripParensOnce s =
  let t = trimStr s
      n = strLen t
  in if n >= 2 && strAt t 0 == '(' && strAt t (n - 1) == ')'
     then trimStr (strSlice t 1 (n - 2))
     else t

runReplKind :: Families -> [Module] -> Str -> [Module] -> StrMap Scope -> Tables -> Str -> IO ()
runReplKind families renamed queryRaw rmods scopes tbl mainMod = do
  let query = trimStr queryRaw
      sc = case smLookup mainMod scopes of
             Just s  -> s
             Nothing -> die "fhsi internal error: missing session scope"
      decls = concatMap (\(Module _ _ _ _ ds) -> ds) rmods
      te = tblTypeEnv tbl
      (kmap, clsKs) = checkKinds te decls
      clsCand =
        case smLookup query (scClasses sc) of
          Just [c] -> smLookup c clsKs
          _ -> smLookup query clsKs
  case clsCand of
    Just pks -> putStrLn (strConcat [query, " :: ", prettyClassKind pks])
    Nothing ->
      if strEq query "[]" then
        putStrLn "[] :: * -> *"
      else if strEq query "(->)" || strEq query "->" then
        putStrLn "(->) :: * -> * -> *"
      else if strEq query "()" then
        putStrLn "() :: *"
      else
        let toks = lexSource "<interactive>" query
            (pt, rest) = parseType toks
            _ = case rest of
                  (Token _ TkEOF : _) -> ()
                  []                  -> ()
                  (Token l _ : _)     -> dieLoc l (strAppend "unexpected token in :kind query: " query)
            -- A standalone query prefers the type namespace. A quote can
            -- select a homonymous constructor. Family arguments get their
            -- namespace from the corresponding parameter in renameType.
            ptRen = case pt of
              PTCon l q | not (smMember (showQName q) (scTypes sc)) && smMember (showQName q) (scCons sc) ->
                PTTag l (resolveCon sc l q)
              _ -> renameType sc Nothing pt
            statics = staticEnvironment (enumKinds renamed) renamed
            arity = case ptRen of
                      PTCon _ q -> smLookup (showQName q) families
                      _ -> Nothing
            ordinary _ = case arity of
              Just vs -> strJoin " -> " (map (\v -> if isIndexBinder v then displayKind (binderKind v) else "*") vs ++ ["*"])
              Nothing ->
                let normalized = normalizeStatic statics families ptRen
                    shape = if usesIndices families normalized then fst (signatureD families normalized) else normalized
                    ty = expandTy noLoc te (ptypeToTy shape)
                    (k0, KindState ks _) = inferTyKind noLoc kmap [] ty (KindState imEmpty 0)
                in prettyKind (zonkKind ks k0)
            display = case ptRen of
              PTTag l q -> case lookupConInfo tbl (showQName q) of
                Just ci | not (smMember (ciType ci) families) && smMember (ciType ci) (enumKinds rmods) ->
                  ciType ci
                _ -> dieLoc l "constructor does not belong to a finite enumeration"
              _ -> case staticKind statics ptRen of { Just k -> k; Nothing -> ordinary () }
        in putStrLn (strConcat [query, " :: ", display])

-- =========================================================================
-- :info Query (--repl-info)
-- =========================================================================

showDefLoc :: SLoc -> Str
showDefLoc loc@(SLoc f l _) =
  if isNoLoc loc || strNull f then ""
  else strConcat [" \t-- defined at ", f, ":", showInt l]

formatConDecl :: Tables -> Str -> Str
formatConDecl tbl cname =
  case lookupConInfo tbl cname of
    Nothing -> stripCommonPrefix cname
    Just (ConInfo _ _ _ _ flds _ _ fnames isRec _ _) ->
      let cn = stripCommonPrefix cname
      in if null flds then cn
         else if isRec then
           let showFld (mfn, ft) =
                 let fn = case mfn of { Just f -> stripCommonPrefix f; Nothing -> "_" }
                 in strConcat [fn, " :: ", prettyTy ft]
           in strConcat [cn, " { ", strJoin ", " (map showFld (zip fnames flds)), " }"]
         else
           let showArg ft =
                 let vm = buildVarRename (freeTyVarsTy ft)
                 in prettyTyPrec vm 2 ft
           in strConcat [cn, " ", strJoin " " (map showArg flds)]

tyMentionsCon :: Str -> Ty -> Bool
tyMentionsCon target ty =
  case ty of
    TCon c args -> strEq c target || any (tyMentionsCon target) args
    TFun a b    -> tyMentionsCon target a || tyMentionsCon target b
    TApp a b    -> tyMentionsCon target a || tyMentionsCon target b
    _           -> False

formatInst :: Str -> InstanceInfo -> Str
formatInst cls (InstanceInfo loc hdTys ctx _) =
  let allVs = nubStr (concatMap freeTyVarsTy hdTys ++ concatMap freeTyVarsPred ctx)
      vm = buildVarRename allVs
      hdStr = strConcat [stripCommonPrefix cls, " ", strJoin " " (map (prettyTyPrec vm 2) hdTys)]
      ctxStr = case ctx of
                 []  -> ""
                 [p] -> strAppend (prettyPredWith vm p) " => "
                 ps  -> strConcat ["(", strJoin ", " (map (prettyPredWith vm) ps), ") => "]
  in strConcat ["instance ", ctxStr, hdStr, showDefLoc loc]

showInstancesForType :: ClassEnv -> Str -> IO ()
showInstancesForType (ClassEnv _ instMap _) tname =
  let allInsts = smToList instMap
      matchOne (cls, insts) =
        concatMap (\ii@(InstanceInfo _ hdTys _ _) ->
                     if any (tyMentionsCon tname) hdTys then [formatInst cls ii] else []) insts
      linesOut = concatMap matchOne allInsts
  in mapM_ putStrLn linesOut

showTypeInfo :: StrMap Str -> Tables -> Str -> IO Bool
showTypeInfo surface tbl tname =
  case smLookup tname (teSyns (tblTypeEnv tbl)) of
    Just (vs, rhs) -> do
      let lhs = if null vs then stripCommonPrefix tname
                else strConcat [stripCommonPrefix tname, " ", strJoin " " vs]
      putStrLn (strConcat ["type ", lhs, " = ", prettyTy rhs])
      return True
    Nothing ->
      case lookupDataInfo tbl tname of
        Just (DataInfo vs cs loc _) -> do
          let isNt = smMember tname (newtypeReps (tblTypeEnv tbl))
              kw   = if isNt then "newtype " else "data "
              lhs  = if null vs then stripCommonPrefix tname
                     else strConcat [stripCommonPrefix tname, " ", strJoin " " vs]
              rhs  = if null cs then ""
                     else strAppend " = " (strJoin " | " (map (formatConDecl tbl) cs))
          let header = case smLookup tname surface of
                         Just d -> d
                         Nothing -> strConcat [kw, lhs, rhs]
          putStrLn (strAppend header (showDefLoc loc))
          showInstancesForType (tblClasses tbl) tname
          return True
        Nothing ->
          if elemStr tname ["Int", "Char", "Bool", "Float", "Double", "Str", "()", "[]", "Ref", "->"] then do
            putStrLn (strConcat ["data ", tname, " \t-- built-in type"])
            showInstancesForType (tblClasses tbl) tname
            return True
          else case smLookup tname surface of
                 Just text -> do { putStrLn text; return True }
                 _ -> return False

showClassHeader :: Tables -> Str -> IO Bool
showClassHeader tbl cname =
  let ClassEnv clsMap _ _ = tblClasses tbl
  in case smLookup cname clsMap of
       Nothing -> return False
       Just (ClassInfo loc params _ supers sigs _) -> do
         let vm = buildVarRename params
             supStr = case supers of
                        []  -> ""
                        [p] -> strAppend (prettyPredWith vm p) " => "
                        ps  -> strConcat ["(", strJoin ", " (map (prettyPredWith vm) ps), ") => "]
         putStrLn (strConcat ["class ", supStr, stripCommonPrefix cname, " ", strJoin " " params, " where", showDefLoc loc])
         mapM_ (\(mn, sc) -> putStrLn (strConcat ["  ", stripCommonPrefix mn, " :: ", prettyScheme sc])) (smToList sigs)
         return True

showClassInfo :: Tables -> Str -> IO Bool
showClassInfo tbl cname = do
  ok <- showClassHeader tbl cname
  if not ok then return False
  else do
    let ClassEnv _ instMap _ = tblClasses tbl
    case smLookup cname instMap of
      Just insts -> mapM_ (\ii -> putStrLn (formatInst cname ii)) insts
      Nothing    -> return ()
    return True

formatDisplayName :: Str -> Str
formatDisplayName s =
  let nm = stripCommonPrefix s
  in if strNull nm then nm
     else
       let c = strAt nm 0
       in if isAlpha c || c == '_' || c == '(' || c == '[' then nm
          else strConcat ["(", nm, ")"]

displaySig :: StrMap Str -> Str -> Scheme -> Str
displaySig surface name sig =
  case smLookup name surface of
    Just t -> t
    Nothing -> prettyScheme sig

showValInfo :: StrMap Str -> Tables -> Scope -> Str -> Str -> IO Bool
showValInfo surface tbl sc rawNm cname =
  let mLoc = case smLookup cname (tblFcns tbl) of
               Just (l, _) -> l
               Nothing     -> noLoc
      ClassEnv _ _ methOwners = tblClasses tbl
      ownerNote =
        case smLookup cname methOwners of
          Just cls -> strConcat [" \t-- method of class ", stripCommonPrefix cls]
          Nothing  -> showDefLoc mLoc
      showFix =
        case smLookup cname (scFix sc) of
          Just (assoc, prec) ->
            putStrLn (strConcat [showAssoc assoc, " ", showInt prec, " ", stripCommonPrefix cname])
          Nothing ->
            case smLookup rawNm (scFix sc) of
              Just (assoc, prec) ->
                putStrLn (strConcat [showAssoc assoc, " ", showInt prec, " ", rawNm])
              Nothing -> return ()
  in case lookupSig tbl cname of
       Just scTy -> do
         putStrLn (strConcat [formatDisplayName cname, " :: ", displaySig surface cname scTy, ownerNote])
         showFix
         return True
       Nothing ->
         case lookupConInfo tbl cname of
           Just ci -> do
             let cty = constructorType (tblTypeEnv tbl) ci (map TVar (ciTyVars ci))
                 scTy = Scheme (ciTyVars ci) (ciCtx ci) cty
             putStrLn (strConcat [formatDisplayName cname, " :: ", displaySig surface cname scTy])
             showFix
             return True
           Nothing -> return False

runReplInfo :: StrMap Str -> Str -> StrMap Scope -> Tables -> Str -> IO ()
runReplInfo surface rawName scopes tbl mainMod = do
  let q0 = trimStr rawName
      q  = if strLen q0 >= 2 && strAt q0 0 == '(' && strAt q0 (strLen q0 - 1) == ')'
           then if strEq q0 "()" || strEq q0 "(,)" || strEq q0 "(,,)" then q0
                else stripParensOnce q0
           else q0
      sc = case smLookup mainMod scopes of
             Just s  -> s
             Nothing -> die "fhsi internal error: missing session scope"
      tNames = case smLookup q (scTypes sc) of { Just xs -> xs; Nothing -> [] }
      cNames = case smLookup q (scClasses sc) of { Just xs -> xs; Nothing -> [] }
      vNames = case smLookup q (scVals sc) of { Just xs -> xs; Nothing -> [] }
      kNames = case smLookup q (scCons sc) of { Just xs -> xs; Nothing -> [] }
      tNames1 = if null tNames && elemStr q ["Int", "Char", "Bool", "Float", "Double", "Str", "()", "[]", "Ref", "->"]
                then [q] else tNames
  rT <- mapM (showTypeInfo surface tbl) (nubStr tNames1)
  rC <- mapM (showClassInfo tbl) (nubStr cNames)
  rV <- mapM (showValInfo surface tbl sc q) (nubStr (vNames ++ kNames))
  let anyFound = any (\b -> b) (rT ++ rC ++ rV)
  when (not anyFound) $ die (strAppend "Not in scope: " q)

-- =========================================================================
-- :browse Query (--repl-browse)
-- =========================================================================

runReplBrowse :: StrMap Str -> Str -> [Str] -> StrMap ModExports -> Tables -> Str -> IO ()
runReplBrowse surface modRaw loadedMods expMap tbl mainMod = do
  let req = trimStr modRaw
      targetMods =
        if not (strNull req) then [req]
        else if not (null loadedMods) then loadedMods
        else [mainMod]
      browseOne mname =
        case smLookup mname expMap of
          Nothing -> die (strAppend "module not loaded/imported: " mname)
          Just (ModExports ts _ vs _ cs) -> do
            mapM_ (\(_, cn) -> do { _ <- showClassHeader tbl cn; return () }) (smToList cs)
            mapM_ (\(_, tn) -> do
                     case smLookup tn (teSyns (tblTypeEnv tbl)) of
                       Just (tvs, rhs) ->
                         let lhs = if null tvs then stripCommonPrefix tn else strConcat [stripCommonPrefix tn, " ", strJoin " " tvs]
                         in putStrLn (strConcat ["type ", lhs, " = ", prettyTy rhs])
                       Nothing ->
                         case lookupDataInfo tbl tn of
                           Just (DataInfo tvs dcs _ _) ->
                             let isNt = smMember tn (newtypeReps (tblTypeEnv tbl))
                                 kw = if isNt then "newtype " else "data "
                                 lhs = if null tvs then stripCommonPrefix tn else strConcat [stripCommonPrefix tn, " ", strJoin " " tvs]
                                 rhs = if null dcs then "" else strAppend " = " (strJoin " | " (map (formatConDecl tbl) dcs))
                             in case smLookup tn surface of
                                  Just d -> putStrLn d
                                  Nothing -> putStrLn (strConcat [kw, lhs, rhs])
                           Nothing -> case smLookup tn surface of
                             Just text -> putStrLn text
                             Nothing -> return ()) (smToList ts)
            mapM_ (\(nm, vn) ->
                     if strStartsWith "_fhsi_" nm then return ()
                     else case lookupSig tbl vn of
                            Just scTy -> putStrLn (strConcat [nm, " :: ", displaySig surface vn scTy])
                            Nothing   -> return ()) (smToList vs)
  mapM_ browseOne targetMods
