module Fhs.Rename where
import Fhs.Util
import Fhs.StrMap
import Fhs.Syntax

-- =========================================================================
-- Module Exports & Scope Building
-- =========================================================================

-- ModExports types cons vals fixities classes
data ModExports = ModExports (StrMap Str) (StrMap Str) (StrMap Str) (StrMap (Assoc, Int)) (StrMap Str)

emptyExports :: StrMap (Assoc, Int) -> ModExports
emptyExports fx = ModExports smEmpty smEmpty smEmpty fx smEmpty

meTypes :: ModExports -> StrMap Str
meTypes (ModExports t _ _ _ _) = t

meCons :: ModExports -> StrMap Str
meCons (ModExports _ c _ _ _) = c

meVals :: ModExports -> StrMap Str
meVals (ModExports _ _ v _ _) = v

meFix :: ModExports -> StrMap (Assoc, Int)
meFix (ModExports _ _ _ f _) = f

meClasses :: ModExports -> StrMap Str
meClasses (ModExports _ _ _ _ c) = c

-- MemberInfo typeCons typeFields classMethods conFields (all keyed and valued by canonical names)
data MemberInfo = MemberInfo (StrMap [Str]) (StrMap [Str]) (StrMap [Str]) (StrMap [Str])

initMemberInfo :: MemberInfo
initMemberInfo =
  MemberInfo
    (smFromList [("Bool", ["False", "True"]), ("[]", ["[]", ":"]), ("()", ["()"])])
    smEmpty
    smEmpty
    smEmpty

miTypeCons :: MemberInfo -> StrMap [Str]
miTypeCons (MemberInfo tc _ _ _) = tc

miTypeFields :: MemberInfo -> StrMap [Str]
miTypeFields (MemberInfo _ tf _ _) = tf

miClassMethods :: MemberInfo -> StrMap [Str]
miClassMethods (MemberInfo _ _ cm _) = cm

miConFields :: MemberInfo -> StrMap [Str]
miConFields (MemberInfo _ _ _ cf) = cf

lookupMembers :: Str -> StrMap [Str] -> [Str]
lookupMembers k m =
  case smLookup k m of
    Just xs -> xs
    Nothing -> []

-- Scope types cons vals fixities classes conFields indexRoles
data Scope = Scope (StrMap [Str]) (StrMap [Str]) (StrMap [Str]) (StrMap (Assoc, Int)) (StrMap [Str]) (StrMap [Str]) (StrMap [Str])

scTypes :: Scope -> StrMap [Str]
scTypes (Scope t _ _ _ _ _ _) = t

scCons :: Scope -> StrMap [Str]
scCons (Scope _ c _ _ _ _ _) = c

scVals :: Scope -> StrMap [Str]
scVals (Scope _ _ v _ _ _ _) = v

scFix :: Scope -> StrMap (Assoc, Int)
scFix (Scope _ _ _ f _ _ _) = f

scClasses :: Scope -> StrMap [Str]
scClasses (Scope _ _ _ _ c _ _) = c

scConFields :: Scope -> StrMap [Str]
scConFields (Scope _ _ _ _ _ cf _) = cf

scIndexRoles :: Scope -> StrMap [Str]
scIndexRoles (Scope _ _ _ _ _ _ roles) = roles

-- Include arguments accepted by a returned function in the role map.
arrowRoles :: Str -> [Str]
arrowRoles k = case kindArgs k of
  [a,b] | strEq (kindHead k) "$arrow" -> strConcat ["$tag:",a,":_"] : arrowRoles b
  _ -> []

-- Only the parameter positions are needed here. Resolve the family head
-- through the normal imports before looking up its canonical declaration.
-- A constructor must independently be visible at its use site.
indexRoles :: [Module] -> StrMap [Str]
indexRoles ms =
  let collect acc (Module _ m _ _ ds) =
        let put a n vs = if any isIndexBinder vs then smInsert (qualName m n) vs a else a
            add a (DData _ _ n vs cs _) =
              let field (_,t) = fieldRole vs t
                  save b (ConDecl _ c fields _ _) =
                    smInsert (fieldKey (qualName m c)) (map field fields) b
                  save b _ = b
              in case vs of
                   _:_ | not (any isIndexBinder vs) -> foldl save a cs
                   _ -> put a n vs
            add a (DNewtype _ _ n vs _ _) = put a n vs
            add a (DStatic _ n vs k _) = put a n (vs ++ arrowRoles k)
            add a _ = a
        in foldl add acc ds
      roles = foldl collect smEmpty ms
  in if any (any isIndexBinder . snd) (smToList roles) then roles else smEmpty

collectLocalDefs :: MemberInfo -> Module -> (ModExports, MemberInfo)
collectLocalDefs mem0 (Module _ mname _ _ decls) =
  let addClass (m, cm) (DClass loc _ nm _ _ members) =
        if smMember nm m then dieLoc loc (strAppend "duplicate class: " nm)
        else
          let canonC = qualName mname nm
              meths = concatMap (\d -> case d of { DSig _ nms _ _ -> map (qualName mname) nms; _ -> [] }) members
          in (smInsert nm canonC m, smInsert canonC meths cm)
      addClass st _ = st
      (classes, cm1) = foldl addClass (smEmpty, miClassMethods mem0) decls
      addConFields m (IndexedCon _ _ _) = m
      addConFields m (ConDecl _ c fs isRec _) =
        if isRec then
          let fns = map (qualName mname) (foldr (\(mf, _) acc -> case mf of { Just f -> f : acc; Nothing -> acc }) [] fs)
          in smInsert (qualName mname c) fns m
        else m
      go [] ts cs vs fx tc tf cf =
        case filter (\nm -> smMember nm ts) (smKeys classes) of
          nm : _ -> die (strAppend "duplicate type or class: " (qualName mname nm))
          [] -> (ModExports ts cs vs fx classes, MemberInfo tc tf cm1 cf)
      go (d:ds) ts cs vs fx tc tf cf =
        case d of
          DFixity _ assoc prec ops ->
            let fx1 = foldl (\m op -> smInsert (qualName mname op) (assoc, prec) m) fx ops
            in go ds ts cs vs fx1 tc tf cf
          DDefault _ _ -> go ds ts cs vs fx tc tf cf
          DType _ nm _ _ ->
            go ds (smInsert nm (qualName mname nm) ts) cs vs fx tc tf cf
          DStatic _ nm _ _ _ ->
            go ds (smInsert nm (qualName mname nm) ts) cs vs fx tc tf cf
          DData _ _ nm _ cons _ ->
            let canonT = qualName mname nm
                ts1 = smInsert nm canonT ts
                cs1 = foldl (\m c -> smInsert (conDeclName c) (qualName mname (conDeclName c)) m) cs cons
                cCanons = map (\c -> qualName mname (conDeclName c)) cons
                fields (IndexedCon _ _ _) = []
                fields (ConDecl _ _ fs _ _) = foldr (\(mf, _) acc -> case mf of { Just f -> f : acc; Nothing -> acc }) [] fs
                fNames = nubStr (concatMap fields cons)
                vs1 = foldl (\m f -> smInsert f (qualName mname f) m) vs fNames
                fCanons = map (qualName mname) fNames
                tc1 = smInsert canonT cCanons tc
                tf1 = if null fCanons then tf else smInsert canonT fCanons tf
                cf1 = foldl addConFields cf cons
            in go ds ts1 cs1 vs1 fx tc1 tf1 cf1
          DNewtype _ _ nm _ cdecl@(ConDecl _ c fs _ _) _ ->
            let canonT = qualName mname nm
                canonC = qualName mname c
                ts1 = smInsert nm canonT ts
                cs1 = smInsert c canonC cs
                fNames = foldr (\(mf, _) acc -> case mf of { Just f -> f : acc; Nothing -> acc }) [] fs
                vs1 = foldl (\m f -> smInsert f (qualName mname f) m) vs fNames
                fCanons = map (qualName mname) fNames
                tc1 = smInsert canonT [canonC] tc
                tf1 = if null fCanons then tf else smInsert canonT fCanons tf
                cf1 = addConFields cf cdecl
            in go ds ts1 cs1 vs1 fx tc1 tf1 cf1
          DClass _ _ _ _ _ members -> go (members ++ ds) ts cs vs fx tc tf cf
          DInstance _ _ _ _ _ -> go ds ts cs vs fx tc tf cf
          DSig _ nms _ _ ->
            let vs1 = foldl (\m v -> smInsert v (qualName mname v) m) vs nms
            in go ds ts cs vs1 fx tc tf cf
          DEqn _ nm _ _ ->
            go ds ts cs (smInsert nm (qualName mname nm) vs) fx tc tf cf
          DPatBind loc p _ ->
            let pvs = checkLinearPat loc p
                vs1 = foldl (\m v -> smInsert v (qualName mname v) m) vs pvs
            in go ds ts cs vs1 fx tc tf cf
          DForeignImport _ _ _ nm _ ->
            go ds ts cs (smInsert nm (qualName mname nm) vs) fx tc tf cf
          DForeignExport _ _ _ _ _ ->
            go ds ts cs vs fx tc tf cf
  in go decls smEmpty smEmpty smEmpty smEmpty (miTypeCons mem0) (miTypeFields mem0) (miConFields mem0)

addScopeEntry :: Str -> Str -> StrMap [Str] -> StrMap [Str]
addScopeEntry k canon m =
  case smLookup k m of
    Nothing -> smInsert k [canon] m
    Just xs -> if elemStr canon xs then m else smInsert k (canon : xs) m

addMapEntries :: Bool -> Str -> StrMap Str -> StrMap [Str] -> StrMap [Str]
addMapEntries isQual qPfx srcMap dstMap =
  foldl (\m (k, canon) ->
           let m1 = addScopeEntry (qualName qPfx k) canon m
           in if isQual then m1 else addScopeEntry k canon m1)
        dstMap (smToList srcMap)

overrideLocalEntries :: Str -> StrMap Str -> StrMap [Str] -> StrMap [Str]
overrideLocalEntries mname srcMap dstMap =
  foldl (\m (k, canon) ->
           smInsert (qualName mname k) [canon] (smInsert k [canon] m))
        dstMap (smToList srcMap)

mergeFixMap :: StrMap (Assoc, Int) -> StrMap (Assoc, Int) -> StrMap (Assoc, Int)
mergeFixMap src dst =
  foldl (\m (k, v) -> smInsert k v m) dst (smToList src)

filterStrMapNotIn :: StrMap () -> StrMap Str -> StrMap Str
filterStrMapNotIn hidden m =
  smFromList (filter (\(k, _) -> not (smMember k hidden)) (smToList m))

filterImports :: Str -> MemberInfo -> ModExports -> ImportList -> ModExports
filterImports _ _ me ImpAll = me
filterImports impMod mems me (ImpOnly specs) =
  let addItem (ModExports ts cs vs fx cl) spec =
        case spec of
          IVarImp loc v ->
            case smLookup v (meVals me) of
              Just canon -> ModExports ts cs (smInsert v canon vs) fx cl
              Nothing    -> dieLoc loc (strConcat ["module ", impMod, " does not export ", v])
          ITypeImp loc t sub ->
            case smLookup t (meTypes me) of
              Just canonT ->
                let ts1 = smInsert t canonT ts
                    allCons = lookupMembers canonT (miTypeCons mems)
                    allFields = lookupMembers canonT (miTypeFields mems)
                    addAllCon m cc =
                      let bn = unqualName cc
                      in case smLookup bn (meCons me) of
                           Just c2 -> if strEq c2 cc then smInsert bn cc m else m
                           Nothing -> m
                    addAllFld m cf =
                      let bn = unqualName cf
                      in case smLookup bn (meVals me) of
                           Just v2 -> if strEq v2 cf then smInsert bn cf m else m
                           Nothing -> m
                    addOne (cm, vm) nm =
                      case smLookup nm (meCons me) of
                        Just cc ->
                          if elemStr cc allCons then (smInsert nm cc cm, vm)
                          else checkFld cm vm nm
                        Nothing -> checkFld cm vm nm
                    checkFld cm vm nm =
                      case smLookup nm (meVals me) of
                        Just cf ->
                          if elemStr cf allFields then (cm, smInsert nm cf vm)
                          else dieLoc loc (strConcat [nm, " is not an exported constructor or field of ", t])
                        Nothing -> dieLoc loc (strConcat [nm, " is not an exported constructor or field of ", t])
                in case sub of
                     SubNone      -> ModExports ts1 cs vs fx cl
                     SubAll       -> ModExports ts1 (foldl addAllCon cs allCons) (foldl addAllFld vs allFields) fx cl
                     SubSome nms  ->
                       let (cs1, vs1) = foldl addOne (cs, vs) nms
                       in ModExports ts1 cs1 vs1 fx cl
              Nothing ->
                case smLookup t (meClasses me) of
                  Just canonC ->
                    let cl1 = smInsert t canonC cl
                        allMeths = lookupMembers canonC (miClassMethods mems)
                        addAllM m cm =
                          let bn = unqualName cm
                          in case smLookup bn (meVals me) of
                               Just v2 -> if strEq v2 cm then smInsert bn cm m else m
                               Nothing -> m
                        addOneM vm nm =
                          case smLookup nm (meVals me) of
                            Just cm ->
                              if elemStr cm allMeths then smInsert nm cm vm
                              else dieLoc loc (strConcat [nm, " is not an exported method of class ", t])
                            Nothing -> dieLoc loc (strConcat [nm, " is not an exported method of class ", t])
                    in case sub of
                         SubNone     -> ModExports ts cs vs fx cl1
                         SubAll      -> ModExports ts cs (foldl addAllM vs allMeths) fx cl1
                         SubSome nms -> ModExports ts cs (foldl addOneM vs nms) fx cl1
                  Nothing -> dieLoc loc (strConcat ["module ", impMod, " does not export type or class ", t])
  in foldl addItem (emptyExports (meFix me)) specs
filterImports impMod mems me (ImpHiding specs) =
  let collectHide (ht, hc, hv, hcl) spec =
        case spec of
          IVarImp loc v ->
            if smMember v (meVals me) then (ht, hc, smInsert v () hv, hcl)
            else dieLoc loc (strConcat ["module ", impMod, " does not export ", v])
          ITypeImp loc t sub ->
            case smLookup t (meTypes me) of
              Just canonT ->
                let ht1 = smInsert t () ht
                    allCons = lookupMembers canonT (miTypeCons mems)
                    allFields = lookupMembers canonT (miTypeFields mems)
                    hideOne (cm, vm) nm =
                      case smLookup nm (meCons me) of
                        Just cc ->
                          if elemStr cc allCons then (smInsert nm () cm, vm)
                          else hideFld cm vm nm
                        Nothing -> hideFld cm vm nm
                    hideFld cm vm nm =
                      case smLookup nm (meVals me) of
                        Just cf ->
                          if elemStr cf allFields then (cm, smInsert nm () vm)
                          else dieLoc loc (strConcat [nm, " is not an exported constructor or field of ", t])
                        Nothing -> dieLoc loc (strConcat [nm, " is not an exported constructor or field of ", t])
                in case sub of
                     SubNone     -> (ht1, hc, hv, hcl)
                     SubAll      ->
                       (ht1, foldl (\m cc -> smInsert (unqualName cc) () m) hc allCons,
                             foldl (\m cf -> smInsert (unqualName cf) () m) hv allFields, hcl)
                     SubSome nms ->
                       let (hc1, hv1) = foldl hideOne (hc, hv) nms
                       in (ht1, hc1, hv1, hcl)
              Nothing ->
                case smLookup t (meClasses me) of
                  Just canonC ->
                    let hcl1 = smInsert t () hcl
                        allMeths = lookupMembers canonC (miClassMethods mems)
                        hideOneM vm nm =
                          case smLookup nm (meVals me) of
                            Just cm ->
                              if elemStr cm allMeths then smInsert nm () vm
                              else dieLoc loc (strConcat [nm, " is not an exported method of class ", t])
                            Nothing -> dieLoc loc (strConcat [nm, " is not an exported method of class ", t])
                    in case sub of
                         SubNone     -> (ht, hc, hv, hcl1)
                         SubAll      -> (ht, hc, foldl (\m cm -> smInsert (unqualName cm) () m) hv allMeths, hcl1)
                         SubSome nms -> (ht, hc, foldl hideOneM hv nms, hcl1)
                  Nothing ->
                    case sub of
                      SubNone ->
                        if smMember t (meCons me) then (ht, smInsert t () hc, hv, hcl)
                        else dieLoc loc (strConcat ["module ", impMod, " does not export ", t])
                      _ -> dieLoc loc (strConcat ["module ", impMod, " does not export type or class ", t])
      (ht, hc, hv, hcl) = foldl collectHide (smEmpty, smEmpty, smEmpty, smEmpty) specs
  in ModExports
       (filterStrMapNotIn ht (meTypes me))
       (filterStrMapNotIn hc (meCons me))
       (filterStrMapNotIn hv (meVals me))
       (meFix me)
       (filterStrMapNotIn hcl (meClasses me))

builtinTypeScope :: StrMap [Str]
builtinTypeScope =
  smFromList
    [ ("Int",  ["Int"])
    , ("AtomicWords", ["AtomicWords"])
    , ("Bits128", ["Bits128"])
    , ("Float", ["Float"])
    , ("Double", ["Double"])
    , ("Bool", ["Bool"])
    , ("Str",  ["Str"])
    , ("Ref",  ["Ref"])
    , ("[]",   ["[]"])
    , ("()",   ["()"])
    , ("->",   ["->"])
    ]

builtinConScope :: StrMap [Str]
builtinConScope =
  smFromList
    [ ("False", ["False"])
    , ("True",  ["True"])
    , ("[]",    ["[]"])
    , (":",     [":"])
    , ("()",    ["()"])
    ]

builtinFixScope :: StrMap (Assoc, Int)
builtinFixScope = smFromList [(":", (AssocRight, 5))]

buildScope :: StrMap [Str] -> MemberInfo -> StrMap ModExports -> ModExports -> Module -> Scope
buildScope roles mems expMap localExp (Module _ mname _ imps _) =
  let hasPreludeChar =
        if strEq mname "FastPrelude" then smMember "Char" (meTypes localExp)
        else case smLookup "FastPrelude" expMap of
               Just fp -> smMember "Char" (meTypes fp)
               Nothing -> False
      initTypes = if hasPreludeChar then builtinTypeScope else smInsert "Char" ["Char"] builtinTypeScope
      addImp scope@(Scope ts cs vs fx classes cf _) (ImportDecl _ isQual impMod alias impList) =
        case impList of
          ImpOnly [] -> scope
          _ ->
            case smLookup impMod expMap of
              Nothing -> scope
              Just rawMe ->
                let me = filterImports impMod mems rawMe impList
                    qPfx = case alias of { Just al -> al; Nothing -> impMod }
                    ts1 = addMapEntries isQual qPfx (meTypes me) ts
                    cs1 = addMapEntries isQual qPfx (meCons me) cs
                    vs1 = addMapEntries isQual qPfx (meVals me) vs
                    fx1 = mergeFixMap (meFix me) fx
                in Scope ts1 cs1 vs1 fx1 (addMapEntries isQual qPfx (meClasses me) classes) cf roles
      imported@(Scope tsI csI vsI fxI clsI cfI _) =
        foldl addImp (Scope initTypes builtinConScope smEmpty builtinFixScope smEmpty (miConFields mems) roles) imps
      tsL = overrideLocalEntries mname (meTypes localExp) tsI
      csL = overrideLocalEntries mname (meCons localExp) csI
      vsL = overrideLocalEntries mname (meVals localExp) vsI
      fxL = mergeFixMap (meFix localExp) fxI
  in Scope tsL csL vsL fxL (overrideLocalEntries mname (meClasses localExp) clsI) cfI roles

addExportEntry :: SLoc -> Str -> Str -> Str -> StrMap Str -> StrMap Str
addExportEntry loc kind k canon m =
  case smLookup k m of
    Nothing -> smInsert k canon m
    Just prev ->
      if strEq prev canon then m
      else dieLoc loc (strConcat ["conflicting exports for ", kind, " ", k, ": ", prev, " and ", canon])

collectCanonsInScope :: StrMap [Str] -> StrMap ()
collectCanonsInScope m =
  foldl (\acc xs -> foldl (\a c -> smInsert c () a) acc xs) smEmpty (smVals m)

isUnqualKey :: Str -> Bool
isUnqualKey k =
  case qnameMod (splitCanonQName k) of
    Nothing -> True
    Just _  -> False

exportFromScopeMod :: SLoc -> Str -> Str -> StrMap [Str] -> StrMap Str -> StrMap Str
exportFromScopeMod loc kind modAlias scMap dst =
  let step m (k, canons) =
        if not (isUnqualKey k) then m
        else case smLookup (qualName modAlias k) scMap of
               Nothing -> m
               Just qCanons ->
                 let matched = filter (\c -> elemStr c canons) qCanons
                 in foldl (\acc c -> addExportEntry loc kind k c acc) m matched
  in foldl step dst (smToList scMap)

buildModuleExports :: MemberInfo -> Module -> Scope -> ModExports -> ModExports
buildModuleExports _ (Module _ _ Nothing _ _) _ localExp = localExp
buildModuleExports mems (Module _ mname (Just specs) imps _) sc _ =
  let inScopeCons = collectCanonsInScope (scCons sc)
      inScopeVals = collectCanonsInScope (scVals sc)
      impAlias (ImportDecl _ _ im al _) = case al of { Just a -> a; Nothing -> im }
      validModAlias a = strEq a mname || any (\imp -> strEq a (impAlias imp)) imps
      findMemberByBase nm canons inSc =
        let go [] = Nothing
            go (c:rs) = if strEq (unqualName c) nm && smMember c inSc then Just c else go rs
        in go canons
      addSpec (ModExports ts cs vs fx cl) spec =
        case spec of
          EVarExp loc q ->
            let canon = lookupScopeName loc "variable" (scVals sc) q
            in ModExports ts cs (addExportEntry loc "variable" (qnameBase q) canon vs) fx cl
          ETypeExp loc q sub ->
            let key = showQName q
                inT = smLookup key (scTypes sc)
                inC = smLookup key (scClasses sc)
            in case (inT, inC) of
                 (Just [canonT], _) ->
                   let ts1 = addExportEntry loc "type" (qnameBase q) canonT ts
                       allCons = lookupMembers canonT (miTypeCons mems)
                       allFields = lookupMembers canonT (miTypeFields mems)
                       addSubAll (cm, vm) =
                         let cm1 = foldl (\m cc -> if smMember cc inScopeCons then addExportEntry loc "constructor" (unqualName cc) cc m else m) cm allCons
                             vm1 = foldl (\m cf -> if smMember cf inScopeVals then addExportEntry loc "field" (unqualName cf) cf m else m) vm allFields
                         in (cm1, vm1)
                       addSubOne (cm, vm) nm =
                         case findMemberByBase nm allCons inScopeCons of
                           Just cc -> (addExportEntry loc "constructor" nm cc cm, vm)
                           Nothing ->
                             case findMemberByBase nm allFields inScopeVals of
                               Just cf -> (cm, addExportEntry loc "field" nm cf vm)
                               Nothing -> dieLoc loc (strConcat [nm, " is not an in-scope constructor or field of ", key])
                   in case sub of
                        SubNone     -> ModExports ts1 cs vs fx cl
                        SubAll      -> let (cs1, vs1) = addSubAll (cs, vs) in ModExports ts1 cs1 vs1 fx cl
                        SubSome nms -> let (cs1, vs1) = foldl addSubOne (cs, vs) nms in ModExports ts1 cs1 vs1 fx cl
                 (Just (_ : _ : _), _) ->
                   dieLoc loc (strAppend "ambiguous type in export list: " key)
                 (_, Just [canonC]) ->
                   let cl1 = addExportEntry loc "class" (qnameBase q) canonC cl
                       allMeths = lookupMembers canonC (miClassMethods mems)
                       addAllM vm = foldl (\m cm -> if smMember cm inScopeVals then addExportEntry loc "method" (unqualName cm) cm m else m) vm allMeths
                       addOneM vm nm =
                         case findMemberByBase nm allMeths inScopeVals of
                           Just cm -> addExportEntry loc "method" nm cm vm
                           Nothing -> dieLoc loc (strConcat [nm, " is not an in-scope method of class ", key])
                   in case sub of
                        SubNone     -> ModExports ts cs vs fx cl1
                        SubAll      -> ModExports ts cs (addAllM vs) fx cl1
                        SubSome nms -> ModExports ts cs (foldl addOneM vs nms) fx cl1
                 (_, Just (_ : _ : _)) ->
                   dieLoc loc (strAppend "ambiguous class in export list: " key)
                 _ ->
                   dieLoc loc (strAppend "undefined type or class in export list: " key)
          EModExp loc modAlias ->
            if not (validModAlias modAlias)
            then dieLoc loc (strAppend "unknown module in export list: " modAlias)
            else ModExports
                   (exportFromScopeMod loc "type" modAlias (scTypes sc) ts)
                   (exportFromScopeMod loc "constructor" modAlias (scCons sc) cs)
                   (exportFromScopeMod loc "variable" modAlias (scVals sc) vs)
                   fx
                   (exportFromScopeMod loc "class" modAlias (scClasses sc) cl)
  in foldl addSpec (emptyExports (scFix sc)) specs

-- =========================================================================
-- Name Resolution Helpers
-- =========================================================================

stdPreludeNames :: StrMap ()
stdPreludeNames = smFromList (map (\s -> (s, ()))
  [ "Bool", "False", "True", "&&", "||", "not", "otherwise"
  , "Maybe", "Nothing", "Just", "maybe"
  , "Either", "Left", "Right", "either"
  , "Ordering", "LT", "EQ", "GT"
  , "Char", "String", "FilePath", "Int", "Integer", "Word", "Float", "Double", "Rational", "IO"
  , "fst", "snd", "curry", "uncurry"
  , "Eq", "==", "/=", "Ord", "compare", "<", "<=", ">", ">=", "max", "min"
  , "Enum", "succ", "pred", "toEnum", "fromEnum", "enumFrom", "enumFromThen", "enumFromTo", "enumFromThenTo"
  , "Bounded", "minBound", "maxBound"
  , "Num", "+", "-", "*", "negate", "abs", "signum", "fromInteger"
  , "Real", "toRational", "Integral", "quot", "rem", "div", "mod", "quotRem", "divMod", "toInteger"
  , "Fractional", "/", "recip", "fromRational", "RealFrac", "properFraction", "truncate", "round", "ceiling", "floor"
  , "Floating", "pi", "exp", "log", "sqrt", "**", "logBase", "sin", "cos", "tan", "asin", "acos", "atan", "sinh", "cosh", "tanh", "asinh", "acosh", "atanh"
  , "RealFloat", "floatRadix", "floatDigits", "floatRange", "decodeFloat", "encodeFloat", "exponent", "significand", "scaleFloat", "isNaN", "isInfinite", "isDenormalized", "isNegativeZero", "isIEEE", "atan2"
  , "subtract", "even", "odd", "gcd", "lcm", "^", "^^", "fromIntegral", "realToFrac"
  , "Semigroup", "<>", "Monoid", "mempty", "mappend", "mconcat"
  , "Functor", "fmap", "<$", "<$>", "Applicative", "pure", "<*>", "*>", "<*", "liftA2"
  , "Monad", ">>=", ">>", "return", "=<<", "MonadFail", "fail"
  , "Foldable", "foldMap", "foldr", "foldl", "foldr1", "foldl1", "elem", "maximum", "minimum", "sum", "product", "null", "length"
  , "Traversable", "traverse", "sequenceA", "mapM", "sequence", "mapM_", "sequence_"
  , "id", "const", ".", "flip", "$", "$!", "seq", "until", "error", "undefined"
  , "map", "++", "filter", "head", "last", "tail", "init", "!!", "reverse"
  , "and", "or", "any", "all", "concat", "concatMap", "scanl", "scanl1", "scanr", "scanr1"
  , "replicate", "take", "drop", "splitAt", "takeWhile", "dropWhile", "span", "break", "notElem", "lookup"
  , "zip", "zip3", "zipWith", "zipWith3", "unzip", "unzip3", "lines", "words", "unlines", "unwords"
  , "ShowS", "Show", "showsPrec", "show", "showList", "shows", "showChar", "showString", "showParen"
  , "ReadS", "Read", "readsPrec", "readList", "reads", "readParen", "read"
  , "putChar", "putStr", "putStrLn", "print", "getChar", "getLine", "getContents", "interact"
  , "readFile", "writeFile", "appendFile", "readIO", "readLn", "IOError", "ioError", "userError"
  ])

isFastPreludeExtra :: Str -> Bool
isFastPreludeExtra c =
  case splitCanonQName c of
    QName (Just m) base -> strEq m "FastPrelude" && not (smMember base stdPreludeNames)
    _                   -> False

lookupScopeName :: SLoc -> Str -> StrMap [Str] -> QName -> Str
lookupScopeName loc kind m q =
  let key = showQName q
  in case smLookup key m of
       Nothing -> dieLoc loc (strConcat ["undefined ", kind, ": ", key])
       Just [] -> dieLoc loc (strConcat ["undefined ", kind, ": ", key])
       Just [c] -> c
       Just cs ->
         case filter (\c -> not (isFastPreludeExtra c)) cs of
           [c] -> c
           _   ->
             case cs of
               (c1 : c2 : _) -> dieLoc loc (strConcat ["ambiguous ", kind, ": ", key, " (", c1, ", ", c2, ")"])
               _             -> dieLoc loc (strConcat ["undefined ", kind, ": ", key])

resolveType :: Scope -> SLoc -> QName -> QName
-- These names are introduced by the row parser only. A user type
-- named Console still goes through ordinary scope resolution.
resolveType _ _ q@(QName Nothing nm)
  | not (strNull nm) && strAt nm 0 == '$'
    && (strEq nm "$Effect" || strEq nm "$Row" || strEq nm "$RowAlias" || strEq nm "$RowMember"
        || effectLabelBit (strDrop 1 nm) /= 0) = q
resolveType sc loc q@(QName Nothing nm) =
  case getTupleArity nm of
    Just _  -> QName Nothing nm
    Nothing -> splitCanonQName (lookupScopeName loc "type" (scTypes sc) q)
resolveType sc loc q =
  splitCanonQName (lookupScopeName loc "type" (scTypes sc) q)

resolveCon :: Scope -> SLoc -> QName -> QName
resolveCon sc loc q@(QName Nothing nm) =
  case getTupleArity nm of
    Just _  -> QName Nothing nm
    Nothing -> splitCanonQName (lookupScopeName loc "constructor" (scCons sc) q)
resolveCon sc loc q =
  splitCanonQName (lookupScopeName loc "constructor" (scCons sc) q)

resolveVal :: Scope -> StrMap () -> SLoc -> QName -> QName
resolveVal sc locals loc q@(QName Nothing nm) =
  if smMember nm locals then QName Nothing nm
  else splitCanonQName (lookupScopeName loc "variable" (scVals sc) q)
resolveVal sc _ loc q =
  splitCanonQName (lookupScopeName loc "variable" (scVals sc) q)

resolveOp :: Scope -> StrMap () -> SLoc -> QName -> (Bool, QName)
resolveOp sc locals loc q =
  if isConName (qnameBase q)
  then (True, resolveCon sc loc q)
  else (False, resolveVal sc locals loc q)

lookupFixity :: Scope -> QName -> (Assoc, Int)
lookupFixity sc q =
  case smLookup (showQName q) (scFix sc) of
    Just fx -> fx
    Nothing -> (AssocLeft, 9)

-- =========================================================================
-- Fixity Resolution (Shunting Yard)
-- =========================================================================

data OpFrame
  = OpNeg SLoc
  | OpBin SLoc QName Bool Assoc Int

shouldReduceOp :: SLoc -> OpFrame -> Assoc -> Int -> Bool
shouldReduceOp _ (OpNeg _) assoc prec =
  if prec < 6 then True
  else if prec > 6 then False
  else case assoc of
         AssocLeft -> True
         _         -> dieLoc noLoc "cannot mix unary '-' with non-left-associative precedence-6 operator"
shouldReduceOp loc (OpBin _ topQ _ topAssoc topPrec) assoc prec =
  if topPrec > prec then True
  else if topPrec < prec then False
  else case (topAssoc, assoc) of
         (AssocLeft,  AssocLeft)  -> True
         (AssocRight, AssocRight) -> False
         _ -> dieLoc loc (strConcat ["cannot mix operators of same precedence: ", showQName topQ])

reduceOneExpr :: OpFrame -> [Expr] -> [Expr]
reduceOneExpr (OpNeg nloc) (v : vs) = ENeg nloc v : vs
reduceOneExpr (OpBin oloc q isCon _ _) (r : l : vs) =
  let opE = if isCon then ECon oloc q else EVar oloc q
  in EApp oloc (EApp oloc opE l) r : vs
reduceOneExpr _ _ = die "internal error: operator stack underflow in expression fixity resolution"

reduceWhileExpr :: SLoc -> Assoc -> Int -> [OpFrame] -> [Expr] -> ([OpFrame], [Expr])
reduceWhileExpr _ _ _ [] vals = ([], vals)
reduceWhileExpr loc assoc prec (f : fs) vals =
  if shouldReduceOp loc f assoc prec
  then reduceWhileExpr loc assoc prec fs (reduceOneExpr f vals)
  else (f : fs, vals)

reduceAllExpr :: [OpFrame] -> [Expr] -> Expr
reduceAllExpr []     [v]  = v
reduceAllExpr (f:fs) vals = reduceAllExpr fs (reduceOneExpr f vals)
reduceAllExpr _      _    = die "internal error: malformed expression stack after fixity resolution"

resolveExprChain :: Scope -> StrMap () -> SLoc -> Bool -> Expr -> [(SLoc, QName, Expr)] -> Expr
resolveExprChain sc locals loc hasNeg e0 ops =
  let initOps  = if hasNeg then [OpNeg loc] else []
      initVals = [e0]
      go [] opStk valStk = reduceAllExpr opStk valStk
      go ((oloc, qop, rhs) : rest) opStk valStk =
        let (isCon, qres) = resolveOp sc locals oloc qop
            (assoc, prec) = lookupFixity sc qres
            (opStk1, valStk1) = reduceWhileExpr oloc assoc prec opStk valStk
            opStk2 = OpBin oloc qres isCon assoc prec : opStk1
        in go rest opStk2 (rhs : valStk1)
  in go ops initOps initVals

reduceOnePat :: OpFrame -> [Pat] -> [Pat]
reduceOnePat (OpBin oloc q _ _ _) (r : l : vs) = PCon oloc q [l, r] : vs
reduceOnePat _ _ = die "internal error: operator stack underflow in pattern fixity resolution"

reduceWhilePat :: SLoc -> Assoc -> Int -> [OpFrame] -> [Pat] -> ([OpFrame], [Pat])
reduceWhilePat _ _ _ [] vals = ([], vals)
reduceWhilePat loc assoc prec (f : fs) vals =
  if shouldReduceOp loc f assoc prec
  then reduceWhilePat loc assoc prec fs (reduceOnePat f vals)
  else (f : fs, vals)

reduceAllPat :: [OpFrame] -> [Pat] -> Pat
reduceAllPat []     [v]  = v
reduceAllPat (f:fs) vals = reduceAllPat fs (reduceOnePat f vals)
reduceAllPat _      _    = die "internal error: malformed pattern stack after fixity resolution"

resolvePatChain :: Scope -> SLoc -> Pat -> [(SLoc, QName, Pat)] -> Pat
resolvePatChain sc _ p0 ops =
  let go [] opStk valStk = reduceAllPat opStk valStk
      go ((oloc, qop, rhs) : rest) opStk valStk =
        let qres = resolveCon sc oloc qop
            (assoc, prec) = lookupFixity sc qres
            (opStk1, valStk1) = reduceWhilePat oloc assoc prec opStk valStk
            opStk2 = OpBin oloc qres True assoc prec : opStk1
        in go rest opStk2 (rhs : valStk1)
  in go ops [] [p0]

-- =========================================================================
-- Pattern & Declaration Bound-Variable Collection
-- =========================================================================

patBoundVars :: Pat -> [Str]
patBoundVars p0 =
  let go (PWild _)            acc = acc
      go (PVar _ v)           acc = v : acc
      go (PInt _ _)           acc = acc
      go (PBigInt _ _)        acc = acc
      go (PFloat _ _)         acc = acc
      go (PChar _ _)          acc = acc
      go (PStr _ _)           acc = acc
      go (PCon _ _ ps)        acc = foldl (\a x -> go x a) acc ps
      go (PRec _ _ fs _)      acc = foldl (\a (_, _, p) -> go p a) acc fs
      go (PInfixChain _ p os) acc = foldl (\a (_, _, r) -> go r a) (go p acc) os
      go (PInfix _ l _ r)     acc = go r (go l acc)
      go (PAs _ v p)          acc = go p (v : acc)
      go (PTuple _ ps)        acc = foldl (\a x -> go x a) acc ps
      go (PList _ ps)         acc = foldl (\a x -> go x a) acc ps
      go (PParen _ p)         acc = go p acc
      go (PSig _ p _)         acc = go p acc
  in reverse (go p0 [])

declBoundVars :: [Decl] -> [Str]
declBoundVars ds =
  let go []     acc = acc
      go (d:rs) acc =
        case d of
          DEqn _ nm _ _  -> go rs (nm : acc)
          DPatBind _ p _ -> go rs (patBoundVars p ++ acc)
          _              -> go rs acc
  in go ds []

extendLocals :: [Str] -> StrMap () -> StrMap ()
extendLocals vs m = foldl (\acc v -> smInsert v () acc) m vs

checkLinearPats :: SLoc -> [Pat] -> [Str]
checkLinearPats loc ps =
  let go [] _ acc = reverse acc
      go (v:vs) seen acc =
        if smMember v seen
        then dieLoc loc (strAppend "conflicting definitions for pattern variable: " v)
        else go vs (smInsert v () seen) (v : acc)
  in go (concatMap patBoundVars ps) smEmpty []

checkLinearPat :: SLoc -> Pat -> [Str]
checkLinearPat loc p = checkLinearPats loc [p]

-- =========================================================================
-- AST Renaming Traversal
-- =========================================================================

exportSize :: ModExports -> Int
exportSize (ModExports ts cs vs fx cl) =
  length (smKeys ts) + length (smKeys cs) + length (smKeys vs) + length (smKeys fx) + length (smKeys cl)

totalExportSize :: StrMap ModExports -> Int
totalExportSize em = sum (map exportSize (smVals em))

renameProgram :: [Module] -> [Module]
renameProgram mods =
  let (rmods, _, _) = renameProgramWithScopes mods
  in rmods

renameProgramWithScopes :: [Module] -> ([Module], StrMap ModExports, StrMap Scope)
renameProgramWithScopes mods =
  let -- Pass 1: collect all local definitions and member metadata across all modules
      collectAll (mems, lmap) md@(Module _ mname _ _ _) =
        let (localExp, mems1) = collectLocalDefs mems md
        in (mems1, smInsert mname localExp lmap)
      (memsAll, localExpMap) = foldl collectAll (initMemberInfo, smEmpty) mods
      getLocal mname =
        case smLookup mname localExpMap of
          Just le -> le
          Nothing -> emptyExports smEmpty
      -- Pass 2: fixed-point export table computation (supports cyclic imports & re-exports)
      runExportRound expMap =
        foldl (\em md@(Module _ mname _ _ _) ->
                 let localExp = getLocal mname
                     sc = buildScope smEmpty memsAll em localExp md
                     modExp = buildModuleExports memsAll md sc localExp
                 in smInsert mname modExp em)
              expMap mods
      fixExports remRounds em prevSz =
        let em1 = runExportRound em
            sz1 = totalExportSize em1
        in if remRounds <= 1 || sz1 == prevSz then em1
           else fixExports (remRounds - 1) em1 sz1
      finalExpMap = fixExports (length mods + 2) localExpMap (-1)
      -- Pass 3: rename every module against the complete export tables
      roles = indexRoles mods
      renOne (rmAcc, scMap) md@(Module _ mname _ _ _) =
        let sc = buildScope roles memsAll finalExpMap (getLocal mname) md
        in (renameModule sc md : rmAcc, smInsert mname sc scMap)
      (rmRev, scopes) = foldl renOne ([], smEmpty) mods
  in (reverse rmRev, finalExpMap, scopes)

renameModule :: Scope -> Module -> Module
renameModule sc (Module loc mname exps imps decls) =
  let checkDefaults [] _ = ()
      checkDefaults (DDefault dloc _ : rs) seen =
        if seen then dieLoc dloc "multiple default declarations in module"
        else checkDefaults rs True
      checkDefaults (_ : rs) seen = checkDefaults rs seen
      _ = checkDefaults decls False
      go [] _ acc = concat (reverse acc)
      go (d:rs) pbIdx acc =
        let (ds1, pbIdx1) = renameTopDecl sc mname pbIdx d
        in go rs pbIdx1 (ds1 : acc)
      decls1 = go decls 0 []
  in Module loc mname exps imps decls1

renameTopDecl :: Scope -> Str -> Int -> Decl -> ([Decl], Int)
renameTopDecl sc mname pbIdx d =
  case d of
    DFixity _ _ _ _ -> ([], pbIdx)
    DDefault loc ts -> ([DDefault loc (map (renameType sc Nothing) ts)], pbIdx)
    DType loc nm vs ty ->
      ([DType loc (qualName mname nm) vs (renameType sc (Just vs) ty)], pbIdx)
    DStatic loc nm vs k rules ->
      let kind = renameIndexKind sc loc k
          params = map (renameBinder sc loc) vs
          term = renameIndexTerm sc Nothing
          equation (StaticRule l ps rhs) =
            if length ps /= length params then dieLoc l "type family equation arity mismatch"
            else let Scope a b c d e f roles = sc
                     add r (v,PTVar _ x) | strEq (kindHead (binderKind v)) "$arrow" =
                       smInsert (strAppend "$callback:" x) (arrowRoles (binderKind v)) r
                     add r _ = r
                     local = Scope a b c d e f (foldl add roles (zip params ps))
                 in StaticRule l (map (\(v,p) -> term (binderKind v) p) (zip params ps)) (renameIndexTerm local Nothing kind rhs)
      in ([DStatic loc (qualName mname nm) params kind (map equation rules)],pbIdx)
    DData loc ctx nm vs cons ds ->
      let renField (mf, t) = (case mf of { Just f -> Just (qualName mname f); Nothing -> Nothing }, renameType sc (Just vs) t)
          renCon (ConDecl cloc c fts isRec isInf) = ConDecl cloc (qualName mname c) (map renField fts) isRec isInf
          renCon (IndexedCon cloc c t) = IndexedCon cloc (qualName mname c) (renameType sc Nothing t)
          cons1 = map renCon cons
      in ([DData loc (map (renameConstraint sc) ctx) (qualName mname nm) (map (renameBinder sc loc) vs) cons1 (renameDeriving sc ds)], pbIdx)
    DNewtype loc ctx nm vs (ConDecl cloc c fts isRec isInf) ds ->
      let renField (mf, t) = (case mf of { Just f -> Just (qualName mname f); Nothing -> Nothing }, renameType sc (Just vs) t)
      in ([DNewtype loc (map (renameConstraint sc) ctx) (qualName mname nm) (map (renameBinder sc loc) vs) (ConDecl cloc (qualName mname c) (map renField fts) isRec isInf) (renameDeriving sc ds)], pbIdx)
    DClass loc ctx nm vs fds members ->
      if elemStr nm ["Subset", "Has", "Lacks"]
      then dieLoc loc (strAppend "reserved row constraint cannot be declared as a class: " nm)
      else ([DClass loc (map (renameConstraint sc) ctx) (qualName mname nm) vs fds
              (concatMap (renameClassMember sc mname) members)], pbIdx)
    DInstance loc ctx q tys members ->
      let reserved = case qnameMod q of { Nothing -> elemStr (qnameBase q) ["Subset", "Has", "Lacks"]; _ -> False }
      in if reserved
         then dieLoc loc (strAppend "row constraint cannot have instances: " (qnameBase q))
         else
           let cls = splitCanonQName (lookupScopeName loc "class" (scClasses sc) q)
           in case qnameMod cls of
                Just owner ->
                  ([DInstance loc (map (renameConstraint sc) ctx) cls (map (renameType sc Nothing) tys)
                      (concatMap (renameInstanceMember sc owner) members)], pbIdx)
                Nothing -> dieLoc loc "expected a qualified class name after renaming"
    DSig loc nms ctx ty ->
      ([DSig loc (map (qualName mname) nms) (map (renameConstraint sc) ctx) (renameType sc Nothing ty)], pbIdx)
    DEqn loc nm pats rhs ->
      let pats1 = map (renamePat sc) pats
          locals = extendLocals (checkLinearPats loc pats1) smEmpty
          rhs1 = renameRhs sc locals rhs
      in ([DEqn loc (qualName mname nm) pats1 rhs1], pbIdx)
    DPatBind loc p rhs ->
      let p1 = renamePat sc p
          pvs = checkLinearPat loc p1
          rhs1 = renameRhs sc smEmpty rhs
      in case p1 of
           PVar _ v -> ([DEqn loc (qualName mname v) [] rhs1], pbIdx)
           _ ->
             let tmp = strAppend "$patbind_" (showInt pbIdx)
                 qtmp = qualName mname tmp
                 tmpEqn = DEqn loc qtmp [] rhs1
                 mkProj v =
                   let body = ECase loc (EVar loc (QName (Just mname) tmp))
                                [Alt loc p1 [GuardedRhs loc [] (EVar loc (QName Nothing v))] []]
                   in DEqn loc (qualName mname v) [] (Rhs loc [GuardedRhs loc [] body] [])
             in (tmpEqn : map mkProj pvs, pbIdx + 1)
    DForeignImport loc conv ent nm pty ->
      ([DForeignImport loc conv ent (qualName mname nm) (renameType sc Nothing pty)], pbIdx)
    DForeignExport loc conv cname nm pty ->
      let q = resolveVal sc smEmpty loc (QName Nothing nm)
      in ([DForeignExport loc conv cname (showQName q) (renameType sc Nothing pty)], pbIdx)

renameConstraint :: Scope -> PConstraint -> PConstraint
renameConstraint sc (PConstraint loc q ts) =
  if strEq (qnameBase q) "~"
  then PConstraint loc (QName Nothing "~") (map (renameType sc Nothing) ts)
  else if isRowPredName (qnameBase q) && (case qnameMod q of { Nothing -> True; _ -> False })
  then PConstraint loc (QName Nothing (qnameBase q)) (map (renameType sc Nothing) ts)
  else PConstraint loc (splitCanonQName (lookupScopeName loc "class" (scClasses sc) q)) (map (renameType sc Nothing) ts)

renameDeriving :: Scope -> Deriving -> Deriving
renameDeriving sc = go []
  where
    go _ [] = []
    go seen ((loc, q):rest) =
      let cls = lookupScopeName loc "class" (scClasses sc) q
      in if elemStr cls seen then dieLoc loc (strAppend "duplicate class in deriving clause: " cls)
         else (loc, splitCanonQName cls) : go (cls : seen) rest

renameClassMember :: Scope -> Str -> Decl -> [Decl]
renameClassMember sc owner d =
  case d of
    DSig _ _ _ _    -> fst (renameTopDecl sc owner 0 d)
    DEqn _ _ _ _    -> fst (renameTopDecl sc owner 0 d)
    DFixity _ _ _ _ -> []
    _ -> die "expected a method signature, default equation or fixity in class"

renameInstanceMember :: Scope -> Str -> Decl -> [Decl]
renameInstanceMember sc owner d@(DEqn _ _ _ _) = fst (renameTopDecl sc owner 0 d)
renameInstanceMember _ _ _ = die "expected a method equation in instance"

addLocalFixities :: Scope -> [Decl] -> Scope
addLocalFixities (Scope ts cs vs fx cl cf roles) ds =
  let addF m (DFixity _ assoc prec ops) = foldl (\acc op -> smInsert op (assoc, prec) acc) m ops
      addF m _ = m
  in Scope ts cs vs (foldl addF fx ds) cl cf roles

renameLocalDecl :: Scope -> StrMap () -> Decl -> [Decl]
renameLocalDecl sc locals d =
  case d of
    DFixity _ _ _ _ -> []
    DDefault loc _  -> dieLoc loc "local default declarations are not supported"
    DType loc _ _ _   -> dieLoc loc "local type declarations are not supported"
    DStatic loc _ _ _ _ -> dieLoc loc "local type families are not supported"
    DData loc _ _ _ _ _ -> dieLoc loc "local data declarations are not supported"
    DNewtype loc _ _ _ _ _ -> dieLoc loc "local newtype declarations are not supported"
    DClass loc _ _ _ _ _ -> dieLoc loc "local class declarations are not supported"
    DInstance loc _ _ _ _ -> dieLoc loc "local instance declarations are not supported"
    DForeignImport loc _ _ _ _ -> dieLoc loc "local foreign declarations are not supported"
    DForeignExport loc _ _ _ _ -> dieLoc loc "local foreign declarations are not supported"
    DSig loc nms ctx ty ->
      [DSig loc nms (map (renameConstraint sc) ctx) (renameType sc Nothing ty)]
    DEqn loc nm pats rhs ->
      let pats1 = map (renamePat sc) pats
          locals1 = extendLocals (checkLinearPats loc pats1) locals
          rhs1 = renameRhs sc locals1 rhs
      in [DEqn loc nm pats1 rhs1]
    DPatBind loc p rhs ->
      let p1 = renamePat sc p
          _ = checkLinearPat loc p1
          rhs1 = renameRhs sc locals rhs
      in [DPatBind loc p1 rhs1]

declBoundVarsInScope :: Scope -> [Decl] -> [Str]
declBoundVarsInScope sc ds =
  let go []     acc = acc
      go (d:rs) acc =
        case d of
          DEqn _ nm _ _  -> go rs (nm : acc)
          DPatBind _ p _ -> go rs (patBoundVars (renamePat sc p) ++ acc)
          _              -> go rs acc
  in go ds []

renameLocalDecls :: Scope -> StrMap () -> [Decl] -> (Scope, StrMap (), [Decl])
renameLocalDecls sc locals ds =
  let sc1 = addLocalFixities sc ds
      locals1 = extendLocals (declBoundVarsInScope sc1 ds) locals
      ds1 = concatMap (renameLocalDecl sc1 locals1) ds
  in (sc1, locals1, ds1)

renameIndexKind :: Scope -> SLoc -> Str -> Str
renameIndexKind sc l k =
  let resolve n = if elemStr n ["[]","$pair","$arrow"] then n else showQName (resolveType sc l (splitCanonQName n))
  in if strEq k "Nat" || kindParameter k then k
     else if payloadKind k then kindApp (resolve (kindHead k)) (map (renameIndexKind sc l) (kindArgs k))
     else resolve k

renameBinder :: Scope -> SLoc -> Str -> Str
renameBinder sc l v =
  if strStartsWith "$tag:" v then
    strConcat ["$tag:",renameIndexKind sc l (binderKind v),":",binderName v]
  else v

-- Resolve each field in the expected kind. The complete renamed data
-- declaration is validated separately before accepting any promoted term.
anonymousHead :: PType -> Bool
anonymousHead (PTApp _ f _) = anonymousHead f
anonymousHead (PTLam _ _ _) = True
anonymousHead _ = False

renameIndexTerm :: Scope -> Maybe [Str] -> Str -> PType -> PType
renameIndexTerm (Scope a b c d e f roles) allowed k (PTLam l x body) =
  let (dom,out) = case kindArgs k of
        [u,v] | strEq (kindHead k) "$arrow" -> (u,v)
        _ | kindParameter k -> (k,k)
        _ -> dieLoc l "static lambda requires a function kind"
      local = Scope a b c d e f (smInsert (strAppend "$callback:" x) (arrowRoles dom) roles)
      scope = case allowed of { Just vs -> Just (x:vs); _ -> Nothing }
  in PTLam l x (renameIndexTerm local scope out body)
renameIndexTerm sc allowed k t@(PTApp _ _ _) | anonymousHead t =
  let rename (PTApp l f a) = PTApp l (rename f) (renameIndexTerm sc allowed "a" a)
      rename h = renameIndexTerm sc allowed "a" h
  in rename t
renameIndexTerm sc allowed k t | strEq (kindHead k) "$arrow" = renameType sc allowed t
renameIndexTerm sc allowed k t | payloadKind k || kindParameter k =
  let finish l q args =
        let c = if elemStr (showQName q) [":","[]",","] then q else resolveCon sc l q
            roles = if strEq (showQName c) ":" then ["$0","self"]
                    else if strEq (showQName c) "," then ["$0","$1"]
                    else lookupMembers (fieldKey (showQName c)) (scIndexRoles sc)
            field (x,r) = renameIndexTerm sc allowed (indexFieldKind k r) x
            fields = map field (zip args (roles ++ map (\_ -> "self") args))
        in foldl (PTApp l) (PTTag l c) fields
      spine (PTApp _ f x) args = spine f (x:args)
      spine (PTTag l q) args = finish l q args
      -- A polymorphic domain can itself be instantiated at an arrow.
      -- Keep a visible family in the type namespace when no promoted
      -- constructor of that name is in scope.
      spine h@(PTCon l q) [] | kindParameter k && smMember (showQName q) (scTypes sc) &&
                               not (smMember (showQName q) (scCons sc)) = renameType sc allowed h
      spine (PTCon l q) args | null args || smMember (showQName q) (scCons sc) = finish l q args
      spine _ _ = renameType sc allowed t
  in case t of
       PTTuple l [a,b] -> finish l (QName Nothing ",") [a,b]
       PTList l x | strEq (kindHead k) "[]" || kindParameter k -> finish l (QName Nothing ":") [x,PTCon l (QName Nothing "[]")]
       _ -> spine t []
renameIndexTerm sc allowed k (PTCon l q) | not (strEq k "Nat") = PTCon l (resolveCon sc l q)
renameIndexTerm sc allowed _ t = renameType sc allowed t

renameType :: Scope -> Maybe [Str] -> PType -> PType
renameType sc mAllowed pt =
  case pt of
    PTWild loc -> PTWild loc
    PTLam l _ _ -> dieLoc l "static lambda requires a function kind"
    PTNat l n -> PTNat l n
    PTTag l q -> PTTag l (resolveCon sc l q)
    PTArith l op a b -> PTArith l op (renameType sc mAllowed a) (renameType sc mAllowed b)
    PTRequire l ps b -> PTRequire l (map (renameType sc mAllowed) ps) (renameType sc mAllowed b)
    PTDep l piBinder v dom b -> PTDep l piBinder v (renameType sc mAllowed dom) (renameType sc Nothing b)
    PTVar loc v ->
      case mAllowed of
        Nothing -> PTVar loc v
        Just vs ->
          if elemStr v vs then PTVar loc v
          else dieLoc loc (strAppend "unbound type variable: " v)
    PTCon loc q     -> PTCon loc (resolveType sc loc q)
    PTApp loc (PTCon l (QName Nothing "$RowMember")) (PTCon l2 q) ->
      case smLookup (showQName q) (scTypes sc) of
        Nothing -> dieLoc l2 (strAppend "unknown effect label: " (showQName q))
        Just [] -> dieLoc l2 (strAppend "unknown effect label: " (showQName q))
        _ -> PTApp loc (PTCon l (QName Nothing "$RowMember")) (PTCon l2 (resolveType sc l2 q))
    PTApp loc (PTCon l (QName Nothing "$RowAlias")) inner ->
      PTApp loc (PTCon l (QName Nothing "$RowAlias")) (renameType sc mAllowed inner)
    PTApp loc a b ->
      if smSize (scIndexRoles sc) == 0 then PTApp loc (renameType sc mAllowed a) (renameType sc mAllowed b)
      else
        let spine (PTApp l f x) =
              let (h,roles) = spine f
                  (arg,rest) = case roles of
                    v:vs | isIndexBinder v -> (renameIndexTerm sc mAllowed (binderKind v) x,vs)
                    _:vs -> (renameType sc mAllowed x,vs)
                    [] -> (renameType sc mAllowed x,[])
              in (PTApp l h arg,rest)
            spine h =
              let r = renameType sc mAllowed h
              in case r of
                   PTCon _ q -> (r,lookupMembers (showQName q) (scIndexRoles sc))
                   PTVar _ v -> (r,lookupMembers (strAppend "$callback:" v) (scIndexRoles sc))
                   _ -> (r,[])
        in fst (spine pt)
    PTFun loc a b   -> PTFun loc (renameType sc mAllowed a) (renameType sc mAllowed b)
    PTList loc a    -> PTList loc (renameType sc mAllowed a)
    PTTuple loc ts  -> PTTuple loc (map (renameType sc mAllowed) ts)
    PTForall loc qvs qctx body ->
      let mAllowed1 = case mAllowed of { Just vs -> Just (qvs ++ vs); Nothing -> Nothing }
          renC (PConstraint cl cq cts) =
            if strEq (qnameBase cq) "~"
            then PConstraint cl (QName Nothing "~") (map (renameType sc mAllowed1) cts)
            else if isRowPredName (qnameBase cq) && (case qnameMod cq of { Nothing -> True; _ -> False })
            then PConstraint cl (QName Nothing (qnameBase cq)) (map (renameType sc mAllowed1) cts)
            else PConstraint cl (splitCanonQName (lookupScopeName cl "class" (scClasses sc) cq)) (map (renameType sc mAllowed1) cts)
      in PTForall loc (map (renameBinder sc loc) qvs) (map renC qctx) (renameType sc mAllowed1 body)

resolveField :: Scope -> SLoc -> QName -> QName
resolveField sc loc q =
  splitCanonQName (lookupScopeName loc "record field" (scVals sc) q)

renamePat :: Scope -> Pat -> Pat
renamePat sc pat =
  case pat of
    PWild loc          -> PWild loc
    PVar loc v         -> PVar loc v
    PInt loc n         -> PInt loc n
    PBigInt loc s      -> PBigInt loc s
    PFloat loc s       -> PFloat loc s
    PChar loc n        -> PChar loc n
    PStr loc s         -> PStr loc s
    PCon loc q ps      -> PCon loc (resolveCon sc loc q) (map (renamePat sc) ps)
    PRec loc q fs hasWild ->
      let q' = resolveCon sc loc q
          fs1 = map (\(fl, qf, p) -> (fl, resolveField sc fl qf, renamePat sc p)) fs
      in if not hasWild then PRec loc q' fs1 False
         else
           let cnm = showQName q'
           in case smLookup cnm (scConFields sc) of
                Nothing -> dieLoc loc (strConcat ["constructor '", unqualName cnm, "' is not a record constructor"])
                Just allFields ->
                  let explicit = map (\(_, qf, _) -> showQName qf) fs1
                      missing = filter (\cf -> not (elemStr cf explicit)) allFields
                      extra = map (\cf -> (loc, splitCanonQName cf, PVar loc (unqualName cf))) missing
                  in PRec loc q' (fs1 ++ extra) False
    PInfixChain loc p0 ops ->
      let p0'  = renamePat sc p0
          ops' = map (\(ol, q, r) -> (ol, q, renamePat sc r)) ops
      in resolvePatChain sc loc p0' ops'
    PInfix loc l q r   -> PCon loc (resolveCon sc loc q) [renamePat sc l, renamePat sc r]
    PAs loc v p        -> PAs loc v (renamePat sc p)
    PTuple loc ps      -> PTuple loc (map (renamePat sc) ps)
    PList loc ps       -> PList loc (map (renamePat sc) ps)
    PParen _ p         -> renamePat sc p
    PSig loc p ty      -> PSig loc (renamePat sc p) (renameType sc Nothing ty)

renameRhs :: Scope -> StrMap () -> Rhs -> Rhs
renameRhs sc locals (Rhs loc grhss wheres) =
  let (sc1, locals1, wheres1) = renameLocalDecls sc locals wheres
      grhss1 = map (renameGuardedRhs sc1 locals1) grhss
  in Rhs loc grhss1 wheres1

renameGuardedRhs :: Scope -> StrMap () -> GuardedRhs -> GuardedRhs
renameGuardedRhs sc locals (GuardedRhs loc stmts body) =
  let (sc1, locals1, stmts1) = renameStmts sc locals stmts
  in GuardedRhs loc stmts1 (renameExpr sc1 locals1 body)

renameExpr :: Scope -> StrMap () -> Expr -> Expr
renameExpr sc locals expr =
  case expr of
    EVar loc q        -> EVar loc (resolveVal sc locals loc q)
    ECon loc q        -> ECon loc (resolveCon sc loc q)
    EInt loc n        -> EInt loc n
    EBigInt loc s     -> EBigInt loc s
    EFloat loc s      -> EFloat loc s
    EChar loc n       -> EChar loc n
    EStr loc s        -> EStr loc s
    EPrim loc p       -> EPrim loc p
    EApp loc f a      -> EApp loc (renameExpr sc locals f) (renameExpr sc locals a)
    ELam loc ps body  ->
      let ps1 = map (renamePat sc) ps
          locals1 = extendLocals (checkLinearPats loc ps1) locals
      in ELam loc ps1 (renameExpr sc locals1 body)
    ELet loc ds body  ->
      let (sc1, locals1, ds1) = renameLocalDecls sc locals ds
      in ELet loc ds1 (renameExpr sc1 locals1 body)
    EIf loc c t e     -> EIf loc (renameExpr sc locals c) (renameExpr sc locals t) (renameExpr sc locals e)
    ECase loc s alts  -> ECase loc (renameExpr sc locals s) (map (renameAlt sc locals) alts)
    EDo loc stmts     ->
      let (_, _, stmts1) = renameStmts sc locals stmts
      in EDo loc stmts1
    ETuple loc es     -> ETuple loc (map (renameExpr sc locals) es)
    EList loc es      -> EList loc (map (renameExpr sc locals) es)
    EListComp loc e quals ->
      let (sc1, locals1, quals1) = renameStmts sc locals quals
      in EListComp loc (renameExpr sc1 locals1 e) quals1
    EEnumFromTo loc a b -> EEnumFromTo loc (renameExpr sc locals a) (renameExpr sc locals b)
    EEnumFromThenTo loc a b c ->
      EEnumFromThenTo loc (renameExpr sc locals a) (renameExpr sc locals b) (renameExpr sc locals c)
    EInfixChain loc hasNeg e0 ops ->
      let e0'  = renameExpr sc locals e0
          ops' = map (\(ol, q, r) -> (ol, q, renameExpr sc locals r)) ops
      in resolveExprChain sc locals loc hasNeg e0' ops'
    ENeg loc e        -> ENeg loc (renameExpr sc locals e)
    ESectL loc e qop  ->
      let (_, qres) = resolveOp sc locals loc qop
      in ESectL loc (renameExpr sc locals e) qres
    ESectR loc qop e  ->
      let (_, qres) = resolveOp sc locals loc qop
      in ESectR loc qres (renameExpr sc locals e)
    ESig loc e ty     -> ESig loc (renameExpr sc locals e) (renameType sc Nothing ty)
    ETypeApp loc e ty -> ETypeApp loc (renameExpr sc locals e) (renameType sc Nothing ty)
    EMultiIf loc gs   -> EMultiIf loc (map (renameGuardedRhs sc locals) gs)
    EParen _ e        -> renameExpr sc locals e
    ERecCon loc q fs hasWild ->
      let q' = resolveCon sc loc q
          fs1 = map (\(fl, qf, e) -> (fl, resolveField sc fl qf, renameExpr sc locals e)) fs
      in if not hasWild then ERecCon loc q' fs1 False
         else
           let cnm = showQName q'
           in case smLookup cnm (scConFields sc) of
                Nothing -> dieLoc loc (strConcat ["constructor '", unqualName cnm, "' is not a record constructor"])
                Just allFields ->
                  let explicit = map (\(_, qf, _) -> showQName qf) fs1
                      missing = filter (\cf -> not (elemStr cf explicit)) allFields
                      extra = map (\cf -> (loc, splitCanonQName cf, EVar loc (resolveVal sc locals loc (QName Nothing (unqualName cf))))) missing
                  in ERecCon loc q' (fs1 ++ extra) False
    ERecUpd loc e fs  -> ERecUpd loc (renameExpr sc locals e) (map (\(fl, qf, v) -> (fl, resolveField sc fl qf, renameExpr sc locals v)) fs)

renameAlt :: Scope -> StrMap () -> Alt -> Alt
renameAlt sc locals (Alt loc p grhss wheres) =
  let p1 = renamePat sc p
      locals1 = extendLocals (checkLinearPat loc p1) locals
      (sc2, locals2, wheres1) = renameLocalDecls sc locals1 wheres
      grhss1 = map (renameGuardedRhs sc2 locals2) grhss
  in Alt loc p1 grhss1 wheres1

renameStmts :: Scope -> StrMap () -> [Stmt] -> (Scope, StrMap (), [Stmt])
renameStmts sc locals [] = (sc, locals, [])
renameStmts sc locals (s : ss) =
  case s of
    SBind loc p e ->
      let e1 = renameExpr sc locals e
          p1 = renamePat sc p
          locals1 = extendLocals (checkLinearPat loc p1) locals
          (sc2, locals2, ss1) = renameStmts sc locals1 ss
      in (sc2, locals2, SBind loc p1 e1 : ss1)
    SLet loc ds ->
      let (sc1, locals1, ds1) = renameLocalDecls sc locals ds
          (sc2, locals2, ss1) = renameStmts sc1 locals1 ss
      in (sc2, locals2, SLet loc ds1 : ss1)
    SExpr loc e ->
      let e1 = renameExpr sc locals e
          (sc2, locals2, ss1) = renameStmts sc locals ss
      in (sc2, locals2, SExpr loc e1 : ss1)
