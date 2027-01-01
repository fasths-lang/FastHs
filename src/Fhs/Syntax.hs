module Fhs.Syntax where
import Fhs.Util

data QName = QName (Maybe Str) Str

qnameMod :: QName -> Maybe Str
qnameMod (QName m _) = m

qnameBase :: QName -> Str
qnameBase (QName _ s) = s

showQName :: QName -> Str
showQName (QName Nothing  s) = s
showQName (QName (Just m) s) = strConcat [m, ".", s]

splitCanonQName :: Str -> QName
splitCanonQName s =
  let n = strLen s
      isModCont c = isAlphaNum c || c == '_' || c == '\''
      scanIdent i = if i < n && isModCont (strAt s i) then scanIdent (i + 1) else i
      go i lastDot =
        if i < n && isUpper (strAt s i)
        then let j = scanIdent (i + 1)
             in if j + 1 < n && strAt s j == '.'
                then go (j + 1) j
                else lastDot
        else lastDot
      dot = go 0 (-1)
  in if dot < 0
     then QName Nothing s
     else QName (Just (strTake dot s)) (strDrop (dot + 1) s)

qnameEq :: QName -> QName -> Bool
qnameEq (QName m1 s1) (QName m2 s2) =
  strEq s1 s2 &&
  case (m1, m2) of
    (Nothing, Nothing) -> True
    (Just a,  Just b)  -> strEq a b
    _                  -> False

data Assoc = AssocLeft | AssocRight | AssocNone

showAssoc :: Assoc -> Str
showAssoc AssocLeft  = "infixl"
showAssoc AssocRight = "infixr"
showAssoc AssocNone  = "infix"

data SubSpec
  = SubNone
  | SubAll
  | SubSome [Str]

data ExportSpec
  = EVarExp SLoc QName
  | ETypeExp SLoc QName SubSpec
  | EModExp SLoc Str

data ImportSpec
  = IVarImp SLoc Str
  | ITypeImp SLoc Str SubSpec

data ImportList
  = ImpAll
  | ImpOnly [ImportSpec]
  | ImpHiding [ImportSpec]

data Module = Module SLoc Str (Maybe [ExportSpec]) [ImportDecl] [Decl]

-- ImportDecl loc isQualified modName alias impList
data ImportDecl = ImportDecl SLoc Bool Str (Maybe Str) ImportList

-- ConDecl loc name fields isRecord isInfix
data ConDecl = ConDecl SLoc Str [(Maybe Str, PType)] Bool Bool
             | IndexedCon SLoc Str PType

conDeclName :: ConDecl -> Str
conDeclName (ConDecl _ c _ _ _) = c
conDeclName (IndexedCon _ c _) = c

-- An internal prefix on kinded Nat binders distinguishes them from
-- ordinary type parameters without reserving any source identifiers.
isIndexBinder :: Str -> Bool
isIndexBinder v = strStartsWith "$nat:" v || strStartsWith "$tag:" v

binderKind :: Str -> Str
binderKind v =
  if strStartsWith "$tag:" v then strDrop 5 (strTake (strLastIndexOf ':' v) v) else "Nat"

binderName :: Str -> Str
binderName v = if isIndexBinder v then strDrop (strLastIndexOf ':' v + 1) v else v

-- Keep the argument boundaries in the private kind spelling. Only a
-- top-level space separates slots, including in a recursive template.
payloadKind :: Str -> Bool
payloadKind k = strIndexOf ' ' k >= 0

kindHead :: Str -> Str
kindHead k = if payloadKind k then strTake (strIndexOf ' ' k) k else k

kindArgs :: Str -> [Str]
kindArgs k =
  let n = strLen k
      pieces start i depth =
        if i == n || (depth == 0 && strAt k i == ' ') then
          let chunk = strSlice k start (i-start)
              arg = if strStartsWith "(" chunk then strSlice chunk 1 (strLen chunk-2) else chunk
          in arg : (if i == n then [] else pieces (i+1) (i+1) 0)
        else let c = strAt k i
             in pieces start (i+1) (if c == '(' then depth+1 else if c == ')' then depth-1 else depth)
      first = strIndexOf ' ' k + 1
  in if first == 0 then [] else pieces first first 0

applyKind :: Str -> Str -> Str
applyKind h k = strConcat [h," ",if payloadKind k then strConcat ["(",k,")"] else k]

kindApp :: Str -> [Str] -> Str
kindApp h ks =
  let size = strLen h + sum (map (\k -> strLen k + 3) ks)
  in if size > 8192 then die "static kind expansion exceeds 8192 bytes" else foldl applyKind h ks

kindParameter :: Str -> Bool
kindParameter k = not (payloadKind k) && strLen k > 0 && isLower (strAt k 0)

kindVars :: Str -> [Str]
kindVars k = if kindParameter k then [k] else concatMap kindVars (kindArgs k)

-- Substitution is simultaneous. An argument may itself contain the
-- caller's kind variables, even ones named like the callee's slots.
mapKind :: (Str -> Str) -> Str -> Str
mapKind f k =
  if payloadKind k then kindApp (kindHead k) (map (mapKind f) (kindArgs k)) else f k

arityKey :: Str -> Str
arityKey h = strAppend "$arity:" h

-- Keep the argument kinds of constructor slots separate from the
-- ordinary kind variables, including any already applied prefix.
slotKey :: Str -> Str
slotKey h = strAppend "$slots:" h

fieldRole :: [Str] -> PType -> Str
fieldRole vs ty =
  let slot _ [] _ = "invalid"
      slot i (p:ps) x = if strEq p x then strAppend "$" (showInt i) else slot (i+1) ps x
      go (PTVar _ x) = slot 0 vs x
      go (PTList _ t) = applyKind "[]" (go t)
      go (PTTuple _ [a,b]) = kindApp "$pair" [go a,go b]
      go t = spine t []
      spine (PTApp _ a b) ts = spine a (go b:ts)
      spine (PTCon _ q) ts = kindApp (showQName q) ts
      spine (PTVar _ x) ts = kindApp (slot 0 vs x) ts
      spine _ _ = "invalid"
  in go ty

indexFieldKind :: Str -> Str -> Str
indexFieldKind k role =
  let slots = [(strAppend "$" (showInt i),a) | (i,a) <- zipIdx (kindArgs k)]
      fill v = case lookupStr v slots of { Just a -> a; _ -> v }
      apply v = if payloadKind v then kindApp (fill (kindHead v)) (map apply (kindArgs v)) else fill v
  in if strEq role "self" || not (payloadKind k) then k else apply role

fieldKey :: Str -> Str
fieldKey = strAppend "$fields:"

consIndex :: SLoc -> PType -> PType -> PType
consIndex l a b = PTApp l (PTApp l (PTTag l (QName Nothing ":")) a) b

displayKind :: Str -> Str
displayKind k =
  let h = kindHead k
      args = map displayKind (kindArgs k)
      render a = if strStartsWith "[" a || strStartsWith "(" a || not (payloadKind a)
                 then a else strConcat ["(",a,")"]
  in case args of
       [a] | strEq h "[]" -> strConcat ["[",a,"]"]
       [a,b] | strEq h "$pair" -> strConcat ["(",a,",",b,")"]
       [a,b] | strEq h "$arrow" -> strConcat ["(",a," -> ",b,")"]
       _ -> strJoin " " (h:map render args)

showBinder :: Str -> Str
showBinder v = if isIndexBinder v then strConcat ["(", binderName v, " :: ", displayKind (binderKind v), ")"] else v

conDeclTypes :: ConDecl -> [PType]
conDeclTypes (ConDecl _ _ fs _ _) = map snd fs

data PConstraint = PConstraint SLoc QName [PType]

type Deriving = [(SLoc, QName)]

data Decl
  = DBudget SLoc Str Int
  | DLegacyIO SLoc
  | DFixity SLoc Assoc Int [Str]
  | DDefault SLoc [PType]
  | DType SLoc Str [Str] PType
  | DData SLoc [PConstraint] Str [Str] [ConDecl] Deriving
  | DNewtype SLoc [PConstraint] Str [Str] ConDecl Deriving
  | DClass SLoc [PConstraint] Str [Str] [([Str], [Str])] [Decl]
  | DInstance SLoc [PConstraint] QName [PType] [Decl]
  | DSig SLoc [Str] [PConstraint] PType
  | DEqn SLoc Str [Pat] Rhs
  | DPatBind SLoc Pat Rhs
  | DForeignImport SLoc Str Str Str PType
  | DForeignExport SLoc Str Str Str PType
  | DStatic SLoc Str [Str] Str [StaticRule]

data StaticRule = StaticRule SLoc [PType] PType

data Rhs = Rhs SLoc [GuardedRhs] [Decl]

data GuardedRhs = GuardedRhs SLoc [Stmt] Expr

data PType
  = PTVar SLoc Str
  | PTCon SLoc QName
  | PTApp SLoc PType PType
  | PTFun SLoc PType PType
  | PTList SLoc PType
  | PTTuple SLoc [PType]
  | PTNat SLoc Str
  | PTTag SLoc QName
  | PTArith SLoc Str PType PType
  | PTLam SLoc Str PType
  | PTRequire SLoc [PType] PType
  | PTDep SLoc Bool Str PType PType
  | PTWild SLoc
  | PTForall SLoc [Str] [PConstraint] PType

-- Only the row parser can introduce the internal '$' names. The list
-- order is also the bit order used by the effect checker.
effectMaxLabels :: Int
effectMaxLabels = 60

effectLabelNames :: [Str]
effectLabelNames =
  ["Console", "FileSystem", "Network", "Clock", "Random", "Process", "Environment", "Foreign", "State"]

validEffectLabels :: [Str] -> Bool
validEffectLabels names =
  let count = length names
      validName s = not (strNull s) && isUpper (strAt s 0) && not (strStartsWith "$" s)
      unique [] _ = True
      unique (x:xs) seen = not (elemStr x seen) && unique xs (x : seen)
  in count > 0 && count <= effectMaxLabels && all validName names && unique names []

effectMaskFor :: [Str] -> Int
effectMaskFor names =
  if not (validEffectLabels names) then 0
  else shlI 1 (length names) - 1

effectAllMask :: Int
effectAllMask =
  case effectLabelNames of
    [_,_,_,_,_,_,_,_,_] -> 511
    names -> effectMaskFor names

effectLabelBitIn :: [Str] -> Str -> Int
effectLabelBitIn names name =
  let go _ [] = 0
      go bit (x:xs) = if strEq x name then bit else go (bit + bit) xs
  in go 1 names

effectLabelBit :: Str -> Int
effectLabelBit name = effectLabelBitIn effectLabelNames name

effectNamesInMask :: [Str] -> Int -> [Str]
effectNamesInMask names mask =
  if mask < 0 then []
  else filter (\s -> andI mask (effectLabelBitIn names s) /= 0) names

isRowPredName :: Str -> Bool
isRowPredName nm = strEq nm "$Subset" || strEq nm "$Has" || strEq nm "$Lacks"

isEffectRowPType :: PType -> Bool
isEffectRowPType (PTCon _ (QName Nothing "$Row")) = True
isEffectRowPType (PTApp _ a _) = isEffectRowPType a
isEffectRowPType _ = False

data Pat
  = PWild SLoc
  | PVar SLoc Str
  | PInt SLoc Int
  | PBigInt SLoc Str
  | PFloat SLoc Str
  | PChar SLoc Int
  | PStr SLoc Str
  | PCon SLoc QName [Pat]
  | PRec SLoc QName [(SLoc, QName, Pat)] Bool
  | PInfixChain SLoc Pat [(SLoc, QName, Pat)]
  | PInfix SLoc Pat QName Pat
  | PAs SLoc Str Pat
  | PTuple SLoc [Pat]
  | PList SLoc [Pat]
  | PParen SLoc Pat
  | PSig SLoc Pat PType

data Expr
  = EVar SLoc QName
  | ECon SLoc QName
  | EInt SLoc Int
  | EBigInt SLoc Str
  | EFloat SLoc Str
  | EChar SLoc Int
  | EStr SLoc Str
  | EPrim SLoc Str
  | EApp SLoc Expr Expr
  | ETypeApp SLoc Expr PType
  | ELam SLoc [Pat] Expr
  | ELet SLoc [Decl] Expr
  | EIf SLoc Expr Expr Expr
  | EMultiIf SLoc [GuardedRhs]
  | ECase SLoc Expr [Alt]
  | EDo SLoc [Stmt]
  | ETuple SLoc [Expr]
  | EList SLoc [Expr]
  | EListComp SLoc Expr [Stmt]
  | EEnumFromTo SLoc Expr Expr
  | EEnumFromThenTo SLoc Expr Expr Expr
  | EInfixChain SLoc Bool Expr [(SLoc, QName, Expr)]
  | ENeg SLoc Expr
  | ESectL SLoc Expr QName
  | ESectR SLoc QName Expr
  | ESig SLoc Expr PType
  | EParen SLoc Expr
  | ERecCon SLoc QName [(SLoc, QName, Expr)] Bool
  | ERecUpd SLoc Expr [(SLoc, QName, Expr)]

data Alt = Alt SLoc Pat [GuardedRhs] [Decl]

data Stmt
  = SBind SLoc Pat Expr
  | SLet SLoc [Decl]
  | SExpr SLoc Expr

patLoc :: Pat -> SLoc
patLoc (PWild l)            = l
patLoc (PVar l _)           = l
patLoc (PInt l _)           = l
patLoc (PBigInt l _)        = l
patLoc (PFloat l _)         = l
patLoc (PChar l _)          = l
patLoc (PStr l _)           = l
patLoc (PCon l _ _)         = l
patLoc (PRec l _ _ _)       = l
patLoc (PInfixChain l _ _)  = l
patLoc (PInfix l _ _ _)     = l
patLoc (PAs l _ _)          = l
patLoc (PTuple l _)         = l
patLoc (PList l _)          = l
patLoc (PParen l _)         = l
patLoc (PSig l _ _)         = l

exprLoc :: Expr -> SLoc
exprLoc (EVar l _)              = l
exprLoc (ECon l _)              = l
exprLoc (EInt l _)              = l
exprLoc (EBigInt l _)           = l
exprLoc (EFloat l _)            = l
exprLoc (EChar l _)             = l
exprLoc (EStr l _)              = l
exprLoc (EPrim l _)             = l
exprLoc (EApp l _ _)            = l
exprLoc (ETypeApp l _ _)        = l
exprLoc (ELam l _ _)            = l
exprLoc (ELet l _ _)            = l
exprLoc (EIf l _ _ _)           = l
exprLoc (EMultiIf l _)          = l
exprLoc (ECase l _ _)           = l
exprLoc (EDo l _)               = l
exprLoc (ETuple l _)            = l
exprLoc (EList l _)             = l
exprLoc (EListComp l _ _)       = l
exprLoc (EEnumFromTo l _ _)     = l
exprLoc (EEnumFromThenTo l _ _ _) = l
exprLoc (EInfixChain l _ _ _)   = l
exprLoc (ENeg l _)              = l
exprLoc (ESectL l _ _)          = l
exprLoc (ESectR l _ _)          = l
exprLoc (ESig l _ _)            = l
exprLoc (EParen l _)            = l
exprLoc (ERecCon l _ _ _)       = l
exprLoc (ERecUpd l _ _)         = l

ptypeLoc :: PType -> SLoc
ptypeLoc (PTVar l _)   = l
ptypeLoc (PTCon l _)   = l
ptypeLoc (PTApp l _ _) = l
ptypeLoc (PTFun l _ _) = l
ptypeLoc (PTList l _)  = l
ptypeLoc (PTTuple l _) = l
ptypeLoc (PTNat l _) = l
ptypeLoc (PTTag l _) = l
ptypeLoc (PTArith l _ _ _) = l
ptypeLoc (PTLam l _ _) = l
ptypeLoc (PTRequire l _ _) = l
ptypeLoc (PTDep l _ _ _ _) = l
ptypeLoc (PTWild l)         = l
ptypeLoc (PTForall l _ _ _) = l

-- Compact AST dumper for --dump-ast
showEffectRow :: PType -> Str
showEffectRow (PTVar _ v) = v
showEffectRow (PTApp _ (PTCon _ (QName Nothing "$RowAlias")) inner) = showPType inner
showEffectRow (PTApp _ (PTCon _ (QName Nothing "$RowMember")) inner) = showPType inner
showEffectRow row =
  let go (PTApp _ prefix (PTVar _ v)) acc = go prefix (v : acc)
      go (PTApp _ prefix (PTApp _ (PTCon _ (QName Nothing "$RowMember")) inner)) acc = go prefix (showPType inner : acc)
      go (PTApp _ prefix (PTCon _ q)) acc = go prefix (strDrop 1 (qnameBase q) : acc)
      go _ acc = strConcat ["[", strJoin ", " acc, "]"]
  in go row []

showPType :: PType -> Str
showPType (PTVar _ v)    = v
showPType (PTCon _ (QName Nothing "$Row")) = "[]"
showPType (PTCon _ q)    = showQName q
showPType (PTApp _ (PTCon _ (QName Nothing "$RowAlias")) inner) = showPType inner
showPType (PTApp _ (PTCon _ (QName Nothing "$RowMember")) inner) = showPType inner
showPType (PTApp _ (PTApp _ (PTCon _ (QName Nothing c)) row) t) | strEq c "$Effect" =
  strConcat ["(Effect ", showEffectRow row, " ", showPType t, ")"]
showPType t@(PTApp _ _ _) | isEffectRowPType t = showEffectRow t
showPType (PTApp _ (PTApp _ (PTTag _ (QName Nothing ":")) a) b) =
  strConcat ["(",showPType a," : ",showPType b,")"]
showPType (PTApp _ (PTApp _ (PTTag _ (QName Nothing ",")) a) b) =
  strConcat ["(",showPType a,", ",showPType b,")"]
showPType (PTApp _ a b)  = strConcat ["(", showPType a, " ", showPType b, ")"]
showPType (PTFun _ a b)  = strConcat ["(", showPType a, " -> ", showPType b, ")"]
showPType (PTList _ a)   = strConcat ["[", showPType a, "]"]
showPType (PTTuple _ ts) = strConcat ["(", strJoin ", " (map showPType ts), ")"]
showPType (PTNat _ n) = n
showPType (PTLam _ v body) = strConcat ["(\\",v," -> ",showPType body,")"]
showPType (PTTag _ (QName Nothing "[]")) = "[]"
showPType (PTTag _ q) = strAppend "'" (showQName q)
showPType (PTArith _ "$rec:power" a b) = strConcat ["(",showPType a," ^ ",showPType b,")"]
showPType (PTArith _ op a b) | strStartsWith "$rec:call:" op =
  let args (PTArith _ "$rec:args" u v) = showPType u:args v
      args _ = []
  in strConcat ["(",strJoin " " (strDrop 10 op:showPType a:args b),")"]
showPType (PTArith _ op a b) = strConcat ["(", showPType a, " ", op, " ", showPType b, ")"]
showPType (PTRequire _ ps b) = strConcat ["(", strJoin ", " (map showPType ps), ") => ", showPType b]
showPType (PTDep _ piBinder v t b) =
  strConcat [if piBinder then "(foreach (" else "(some (", v, " :: ", showPType t,
             if piBinder then ") -> " else ") | ", showPType b, ")"]
showPType (PTWild _)     = "_"
showPType (PTForall _ vs ctx t) =
  strConcat ["(forall ", strJoin " " (map showBinder vs), ". ", showContext ctx, showPType t, ")"]

showPat :: Pat -> Str
showPat (PWild _)            = "_"
showPat (PVar _ v)           = v
showPat (PInt _ n)           = showInt n
showPat (PBigInt _ s)        = s
showPat (PFloat _ s)         = s
showPat (PChar _ n)          = showInt n
showPat (PStr _ s)           = strConcat ["\"", s, "\""]
showPat (PCon _ q ps)        = if null ps then showQName q else strConcat ["(", showQName q, " ", strJoin " " (map showPat ps), ")"]
showPat (PRec _ q fs wc)     =
  let items = map (\(_, f, p) -> strConcat [showQName f, " = ", showPat p]) fs ++ (if wc then [".."] else [])
  in strConcat [showQName q, " {", strJoin ", " items, "}"]
showPat (PInfixChain _ p ops) =
  strConcat ["(", showPat p, strConcat (map (\(_, q, r) -> strConcat [" ", showQName q, " ", showPat r]) ops), ")"]
showPat (PInfix _ l q r)     = strConcat ["(", showPat l, " ", showQName q, " ", showPat r, ")"]
showPat (PAs _ v p)          = strConcat [v, "@", showPat p]
showPat (PTuple _ ps)        = strConcat ["(", strJoin ", " (map showPat ps), ")"]
showPat (PList _ ps)         = strConcat ["[", strJoin ", " (map showPat ps), "]"]
showPat (PParen _ p)         = strConcat ["(", showPat p, ")"]
showPat (PSig _ p t)         = strConcat ["(", showPat p, " :: ", showPType t, ")"]

showConDecl :: ConDecl -> Str
showConDecl (IndexedCon _ c t) = strConcat [c, " :: ", showPType t]
showConDecl (ConDecl _ c fs isRec _) =
  if isRec then
    strConcat [c, " {", strJoin ", " (map (\(mf, t) -> strConcat [case mf of { Just f -> f; Nothing -> "_" }, " :: ", showPType t]) fs), "}"]
  else
    let ts = map snd fs
    in strConcat [c, if null ts then "" else strAppend " " (strJoin " " (map showPType ts))]

showDeclSummary :: Decl -> Str
showDeclSummary (DBudget _ g n) = strConcat ["MaxRegion ", g, " ", showInt n]
showDeclSummary (DLegacyIO _) = "deprecated IO"
showDeclSummary (DFixity _ a p ops) =
  strConcat [showAssoc a, " ", showInt p, " ", strJoin ", " ops]
showDeclSummary (DDefault _ ts) =
  strConcat ["default (", strJoin ", " (map showPType ts), ")"]
showDeclSummary (DType _ nm vs ty) =
  strConcat ["type ", nm, if null vs then "" else strAppend " " (strJoin " " vs), " = ", showPType ty]
showDeclSummary (DStatic _ nm vs k rules) =
  let rule (StaticRule _ ps body) = strConcat [nm," ",strJoin " " (map showPType ps)," = ",showPType body]
  in strConcat ["type family ",nm," ",strJoin " " (map showBinder vs)," :: ",displayKind k,
                " where { ",strJoin "; " (map rule rules)," }"]
showDeclSummary (DData _ _ nm ["$enum"] cs _) =
  strConcat ["index data ",nm," = ",strJoin " | " (map conDeclName cs)]
showDeclSummary (DData _ _ nm vs cs _) | any isIndexBinder vs =
  strConcat ["data ", nm, " ", strJoin " " (map showBinder vs), " where { ", strJoin "; " (map showConDecl cs), " }"]
showDeclSummary (DData _ ctx nm vs cs ds) =
  strConcat ["data ", showContext ctx, nm, if null vs then "" else strAppend " " (strJoin " " vs),
             " = ", strJoin " | " (map showConDecl cs), showDeriving ds]
showDeclSummary (DNewtype _ ctx nm vs c ds) =
  strConcat ["newtype ", showContext ctx, nm, if null vs then "" else strAppend " " (strJoin " " (map showBinder vs)),
             " = ", showConDecl c, showDeriving ds]
showDeclSummary (DClass _ ctx nm vs fds ds) =
  let fdStr = if null fds then ""
              else strAppend " | " (strJoin ", " (map (\(ls, rs) -> strConcat [strJoin " " ls, " -> ", strJoin " " rs]) fds))
  in strConcat ["class ", showContext ctx, nm, " ", strJoin " " vs, fdStr, showMembers ds]
showDeclSummary (DInstance _ ctx cls tys ds) =
  strConcat ["instance ", showContext ctx, showQName cls, " ", strJoin " " (map showPType tys), showMembers ds]
showDeclSummary (DSig _ nms ctx ty) =
  strConcat [strJoin ", " nms, " :: ", showContext ctx, showPType ty]
showDeclSummary (DEqn _ nm ps _) =
  strConcat ["eqn ", nm, if null ps then "" else strAppend " " (strJoin " " (map showPat ps)), " = ..."]
showDeclSummary (DPatBind _ p _) =
  strConcat ["patbind ", showPat p, " = ..."]
showDeclSummary (DForeignImport _ conv ent nm ty) =
  strConcat ["foreign import ", conv, " \"", ent, "\" ", nm, " :: ", showPType ty]
showDeclSummary (DForeignExport _ conv cname nm ty) =
  strConcat ["foreign export ", conv, " \"", cname, "\" ", nm, " :: ", showPType ty]

showDeriving :: Deriving -> Str
showDeriving [] = ""
showDeriving ds = strConcat [" deriving (", strJoin ", " (map (\(_, q) -> showQName q) ds), ")"]

showContext :: [PConstraint] -> Str
showContext [] = ""
showContext cs =
  let showOne (PConstraint _ (QName Nothing "$Subset") [r1, r2]) =
        strConcat ["Subset ", showEffectRow r1, " ", showEffectRow r2]
      showOne (PConstraint _ (QName Nothing "$Has") [PTCon _ lbl, r]) =
        strConcat ["Has ", strDrop 1 (qnameBase lbl), " ", showEffectRow r]
      showOne (PConstraint _ (QName Nothing "$Lacks") [PTCon _ lbl, r]) =
        strConcat ["Lacks ", strDrop 1 (qnameBase lbl), " ", showEffectRow r]
      showOne (PConstraint _ q ts) =
        strConcat [showQName q, " ", strJoin " " (map showPType ts)]
  in strConcat ["(", strJoin ", " (map showOne cs), ") => "]

showMembers :: [Decl] -> Str
showMembers ds = strConcat [" where { ", strJoin "; " (map showDeclSummary ds), " }"]

showSubSpec :: SubSpec -> Str
showSubSpec SubNone      = ""
showSubSpec SubAll       = "(..)"
showSubSpec (SubSome xs) = strConcat ["(", strJoin ", " xs, ")"]

showImportSpec :: ImportSpec -> Str
showImportSpec (IVarImp _ v)    = v
showImportSpec (ITypeImp _ t s) = strAppend t (showSubSpec s)

showImportList :: ImportList -> Str
showImportList ImpAll          = ""
showImportList (ImpOnly xs)    = strConcat [" (", strJoin ", " (map showImportSpec xs), ")"]
showImportList (ImpHiding xs)  = strConcat [" hiding (", strJoin ", " (map showImportSpec xs), ")"]

showImport :: ImportDecl -> Str
showImport (ImportDecl _ q m a il) =
  strConcat [ "import "
            , if q then "qualified " else ""
            , m
            , case a of { Nothing -> ""; Just al -> strAppend " as " al }
            , showImportList il
            ]

showModuleSummary :: Module -> Str
showModuleSummary (Module _ m _ imps decls) =
  strConcat [ "module ", m, " (", showInt (length imps), " imports, ", showInt (length decls), " decls)\n"
            , strJoin "\n" (map (\i -> strAppend "  " (showImport i)) imps)
            , if null imps then "" else "\n"
            , strJoin "\n" (map (\d -> strAppend "  " (showDeclSummary d)) decls)
            ]
