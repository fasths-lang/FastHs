module Fhs.Parser where
import Fhs.Util
import Fhs.Lexer
import Fhs.Syntax

peekLoc :: [Token] -> SLoc
peekLoc (Token l _ : _) = l
peekLoc []              = noLoc

tokDesc :: [Token] -> Str
tokDesc []             = "end of input"
tokDesc (Token _ k : _) = showTokKind k

parseErr :: [Token] -> Str -> a
parseErr ts msg = dieLoc (peekLoc ts) (strConcat [msg, " (got ", tokDesc ts, ")"])

skipSemis :: [Token] -> [Token]
skipSemis (Token _ TkSemi : ts) = skipSemis ts
skipSemis ts                    = ts

expectSemiOrEnd :: [Token] -> [Token]
expectSemiOrEnd (Token _ TkSemi : ts)      = skipSemis ts
expectSemiOrEnd ts@(Token _ TkRBrace : _)  = ts
expectSemiOrEnd ts                         = parseErr ts "expected ';' or '}'"

expectLBrace :: [Token] -> [Token]
expectLBrace (Token _ TkLBrace : ts) = ts
expectLBrace ts                      = parseErr ts "expected '{'"

expectRBrace :: [Token] -> [Token]
expectRBrace (Token _ TkRBrace : ts) = ts
expectRBrace ts                      = parseErr ts "expected '}'"

expectRParen :: [Token] -> [Token]
expectRParen (Token _ TkRParen : ts) = ts
expectRParen ts                      = parseErr ts "expected ')'"

expectRBrack :: [Token] -> [Token]
expectRBrack (Token _ TkRBrack : ts) = ts
expectRBrack ts                      = parseErr ts "expected ']'"

parseModName :: [Token] -> (Str, [Token])
parseModName (Token _ (TkCon c) : ts)    = (c, ts)
parseModName (Token _ (TkQCon m c) : ts) = (qualName m c, ts)
parseModName ts                          = parseErr ts "expected module name"

parseSubItem :: [Token] -> (Str, [Token])
parseSubItem (Token _ (TkVar v) : r) = (v, r)
parseSubItem (Token _ (TkCon c) : r) = (c, r)
parseSubItem (Token _ TkLParen : Token _ (TkSym s) : Token _ TkRParen : r) = (s, r)
parseSubItem (Token _ TkLParen : Token _ (TkConSym s) : Token _ TkRParen : r) = (s, r)
parseSubItem ts = parseErr ts "expected constructor, field, or method name"

parseSubItems :: [Token] -> [Str] -> ([Str], [Token])
parseSubItems (Token _ TkRParen : r) acc = (reverse acc, r)
parseSubItems ts acc =
  let (nm, ts1) = parseSubItem ts
      acc1 = nm : acc
  in case ts1 of
       (Token _ TkComma : Token _ TkRParen : r) -> (reverse acc1, r)
       (Token _ TkComma : r)                    -> parseSubItems r acc1
       (Token _ TkRParen : r)                   -> (reverse acc1, r)
       _ -> parseErr ts1 "expected ',' or ')' in member list"

parseSubSpec :: [Token] -> (SubSpec, [Token])
parseSubSpec (Token _ TkLParen : Token _ TkDotDot : Token _ TkRParen : r) = (SubAll, r)
parseSubSpec (Token _ TkLParen : Token _ TkRParen : r)                    = (SubSome [], r)
parseSubSpec (Token _ TkLParen : r) =
  let (nms, r1) = parseSubItems r []
  in (SubSome nms, r1)
parseSubSpec ts = (SubNone, ts)

parseExportItem :: [Token] -> (ExportSpec, [Token])
parseExportItem (Token loc TkModule : r) =
  let (m, r1) = parseModName r
  in (EModExp loc m, r1)
parseExportItem (Token loc (TkVar v) : r) =
  (EVarExp loc (QName Nothing v), r)
parseExportItem (Token loc (TkQVar m v) : r) =
  (EVarExp loc (QName (Just m) v), r)
parseExportItem (Token loc TkLParen : Token _ (TkSym s) : Token _ TkRParen : r) =
  (EVarExp loc (QName Nothing s), r)
parseExportItem (Token loc TkLParen : Token _ (TkQSym m s) : Token _ TkRParen : r) =
  (EVarExp loc (QName (Just m) s), r)
parseExportItem (Token loc (TkCon c) : r) =
  let (sub, r1) = parseSubSpec r
  in (ETypeExp loc (QName Nothing c) sub, r1)
parseExportItem (Token loc (TkQCon m c) : r) =
  let (sub, r1) = parseSubSpec r
  in (ETypeExp loc (QName (Just m) c) sub, r1)
parseExportItem ts = parseErr ts "expected export item"

parseExportItems :: [Token] -> [ExportSpec] -> ([ExportSpec], [Token])
parseExportItems (Token _ TkRParen : r) acc = (reverse acc, r)
parseExportItems ts acc =
  let (e, ts1) = parseExportItem ts
      acc1 = e : acc
  in case ts1 of
       (Token _ TkComma : Token _ TkRParen : r) -> (reverse acc1, r)
       (Token _ TkComma : r)                    -> parseExportItems r acc1
       (Token _ TkRParen : r)                   -> (reverse acc1, r)
       _ -> parseErr ts1 "expected ',' or ')' in export list"

parseImportItem :: [Token] -> (ImportSpec, [Token])
parseImportItem (Token loc (TkVar v) : r) =
  (IVarImp loc v, r)
parseImportItem (Token loc TkLParen : Token _ (TkSym s) : Token _ TkRParen : r) =
  (IVarImp loc s, r)
parseImportItem (Token loc (TkCon c) : r) =
  let (sub, r1) = parseSubSpec r
  in (ITypeImp loc c sub, r1)
parseImportItem (Token loc TkLParen : Token _ (TkConSym s) : Token _ TkRParen : r) =
  (ITypeImp loc s SubNone, r)
parseImportItem ts = parseErr ts "expected import item"

parseImportItems :: [Token] -> [ImportSpec] -> ([ImportSpec], [Token])
parseImportItems (Token _ TkRParen : r) acc = (reverse acc, r)
parseImportItems ts acc =
  let (i, ts1) = parseImportItem ts
      acc1 = i : acc
  in case ts1 of
       (Token _ TkComma : Token _ TkRParen : r) -> (reverse acc1, r)
       (Token _ TkComma : r)                    -> parseImportItems r acc1
       (Token _ TkRParen : r)                   -> (reverse acc1, r)
       _ -> parseErr ts1 "expected ',' or ')' in import list"

-- =========================================================================
-- Module and Imports
-- =========================================================================

parseModule :: [Token] -> Module
parseModule ts =
  let loc0 = peekLoc ts
  in case ts of
       (Token l TkModule : rest) ->
         let (mname, rest1) = parseModName rest
             (exps, rest2) = case rest1 of
                               (Token _ TkLParen : r) ->
                                 let (es, r1) = parseExportItems r []
                                 in (Just es, r1)
                               _ -> (Nothing, rest1)
             rest3 = case rest2 of
                       (Token _ TkWhere : r) -> r
                       _                     -> parseErr rest2 "expected 'where' in module header"
             (imps, decls, rest4) = parseModuleBody rest3
         in checkEOF rest4 (Module l mname exps imps decls)
       _ ->
         let (imps, decls, rest1) = parseModuleBody ts
         in checkEOF rest1 (Module loc0 "Main" Nothing imps decls)

checkEOF :: [Token] -> Module -> Module
checkEOF (Token _ TkEOF : _) m = m
checkEOF []                  m = m
checkEOF ts                  _ = parseErr ts "unexpected token after module body"

parseModuleBody :: [Token] -> ([ImportDecl], [Decl], [Token])
parseModuleBody ts =
  let ts1 = skipSemis (expectLBrace ts)
      (imps, ts2) = parseImports ts1 []
      (decls, ts3) = parseDecls ts2 []
      ts4 = expectRBrace ts3
  in (imps, decls, ts4)

parseImports :: [Token] -> [ImportDecl] -> ([ImportDecl], [Token])
parseImports ts acc =
  let ts1 = skipSemis ts
  in case ts1 of
       (Token loc TkImport : rest) ->
         let (imp, rest1) = parseImport loc rest
         in parseImports (expectSemiOrEnd rest1) (imp : acc)
       _ -> (reverse acc, ts1)

parseImport :: SLoc -> [Token] -> (ImportDecl, [Token])
parseImport loc ts =
  let (isQual, ts1) =
        case ts of
          (Token _ (TkVar s) : r) -> if strEq s "qualified" then (True, r) else (False, ts)
          _                       -> (False, ts)
      (mname, ts2) = parseModName ts1
      (alias, ts3) =
        case ts2 of
          (Token _ (TkVar s) : r) ->
            if strEq s "as"
            then let (al, r1) = parseModName r in (Just al, r1)
            else (Nothing, ts2)
          _ -> (Nothing, ts2)
      (isHiding, ts4) =
        case ts3 of
          (Token _ (TkVar s) : r) -> if strEq s "hiding" then (True, r) else (False, ts3)
          _                       -> (False, ts3)
      (impList, ts5) =
        case ts4 of
          (Token _ TkLParen : r) ->
            let (items, r1) = parseImportItems r []
            in (if isHiding then ImpHiding items else ImpOnly items, r1)
          _ ->
            if isHiding then parseErr ts4 "expected '(' after 'hiding'"
            else (ImpAll, ts4)
  in (ImportDecl loc isQual mname alias impList, ts5)

-- =========================================================================
-- Declarations
-- =========================================================================

parseDeclBlock :: [Token] -> ([Decl], [Token])
parseDeclBlock ts =
  let ts1 = skipSemis (expectLBrace ts)
      (ds, ts2) = parseDecls ts1 []
  in (ds, expectRBrace ts2)

parseDecls :: [Token] -> [Decl] -> ([Decl], [Token])
parseDecls ts acc =
  let ts1 = skipSemis ts
  in case ts1 of
       (Token _ TkRBrace : _) -> (reverse acc, ts1)
       (Token _ TkEOF : _)    -> (reverse acc, ts1)
       []                     -> (reverse acc, ts1)
       _ ->
         let (d, ts2) = parseDecl ts1
         in parseDecls (expectSemiOrEnd ts2) (d : acc)

parseDecl :: [Token] -> (Decl, [Token])
parseDecl ts =
  case ts of
    (Token loc TkClass    : r) -> parseClassOrInstance True loc r
    (Token loc TkInstance : r) -> parseClassOrInstance False loc r
    (Token loc TkForeign  : r) -> parseForeignDecl loc r
    (Token loc TkDefault  : r) -> parseDefaultDecl loc r
    (Token loc TkInfix    : r) -> parseFixityDecl loc AssocNone r
    (Token loc TkInfixl   : r) -> parseFixityDecl loc AssocLeft r
    (Token loc TkInfixr   : r) -> parseFixityDecl loc AssocRight r
    (Token loc TkType     : r) -> parseTypeDecl loc r
    (Token loc (TkVar "index") : Token _ TkData : r) ->
      case parseDataDecl loc r of
        (DData _ [] n [] cs [],rest) | not (null cs) && all (null . conDeclTypes) cs ->
          (DData loc [] n ["$enum"] cs [],rest)
        _ -> dieLoc loc "index data requires a finite enumeration without fields"
    (Token loc TkData     : r) -> parseDataDecl loc r
    (Token loc TkNewtype  : r) -> parseNewtypeDecl loc r
    _                          -> parseValOrSigDecl ts

peelPTypeApp :: PType -> [PType] -> (PType, [PType])
peelPTypeApp (PTApp _ f a) acc = peelPTypeApp f (a : acc)
peelPTypeApp h             acc = (h, acc)

parseFunDeps :: [Token] -> [([Str], [Str])] -> ([([Str], [Str])], [Token])
parseFunDeps ts acc =
  let (ls, ts1) = parseTyVars ts []
      ts2 = case ts1 of
              (Token _ TkRArrow : r) -> r
              _                      -> parseErr ts1 "expected '->' in functional dependency"
      (rs, ts3) = parseTyVars ts2 []
      acc1 = (ls, rs) : acc
  in case ts3 of
       (Token _ TkComma : r) -> parseFunDeps r acc1
       _                     -> (reverse acc1, ts3)

parseClassOrInstance :: Bool -> SLoc -> [Token] -> (Decl, [Token])
parseClassOrInstance isClass loc ts =
  let (ctx, hd, rest0) = parseQualifiedType ts
      (fds, rest) =
        if isClass then
          case rest0 of
            (Token _ TkPipe : r) -> parseFunDeps r []
            _                    -> ([], rest0)
        else ([], rest0)
      (members, end) = case rest of
                         (Token _ TkWhere : r) -> parseDeclBlock r
                         _                     -> ([], rest)
  in case peelPTypeApp hd [] of
       (PTCon _ cls, args) ->
         if null args then dieLoc loc "expected at least one type argument in class or instance head"
         else if isClass then
           case cls of
             QName Nothing nm ->
               let getVar (PTVar _ v) = v
                   getVar t = dieLoc (ptypeLoc t) "class parameters must be type variables"
               in (DClass loc ctx nm (map getVar args) fds members, end)
             _ -> dieLoc loc "class name cannot be qualified in declaration"
         else (DInstance loc ctx cls args members, end)
       _ -> dieLoc loc "expected a class or instance head"

parseFixityDecl :: SLoc -> Assoc -> [Token] -> (Decl, [Token])
parseFixityDecl loc assoc ts =
  let (prec, ts1) =
        case ts of
          (Token _ (TkInt p) : r) ->
            if p < 0 || p > 9 then dieLoc loc "fixity precedence must be between 0 and 9"
            else (p, r)
          _ -> (9, ts)
      (ops, ts2) = parseFixityOps ts1 []
  in (DFixity loc assoc prec ops, ts2)

parseFixityOps :: [Token] -> [Str] -> ([Str], [Token])
parseFixityOps ts acc =
  let (op, ts1) = parseFixityOp ts
      acc1 = op : acc
  in case ts1 of
       (Token _ TkComma : r) -> parseFixityOps r acc1
       _                     -> (reverse acc1, ts1)

parseFixityOp :: [Token] -> (Str, [Token])
parseFixityOp (Token _ (TkSym s) : r)    = (s, r)
parseFixityOp (Token _ (TkConSym s) : r) = (s, r)
parseFixityOp (Token _ TkBacktick : Token _ (TkVar s) : Token _ TkBacktick : r) = (s, r)
parseFixityOp (Token _ TkBacktick : Token _ (TkCon s) : Token _ TkBacktick : r) = (s, r)
parseFixityOp ts = parseErr ts "expected operator in fixity declaration"

parseTyVars :: [Token] -> [Str] -> ([Str], [Token])
parseTyVars (Token _ (TkVar v) : r) acc = parseTyVars r (v : acc)
parseTyVars ts                      acc = (reverse acc, ts)

parseTypeDecl :: SLoc -> [Token] -> (Decl, [Token])
parseTypeDecl loc (Token _ (TkVar "family") : Token _ (TkCon name) : ts) =
  let (vs,rest) = parseBinders ts []
      rules (Token _ TkRBrace : more) acc = (reverse acc,more)
      rules (Token l (TkCon n) : more) acc =
        let args (Token _ TkEq : r) ps =
              let (body,end) = parseIndexSum r
              in rules (expectSemiOrEnd end) (StaticRule l (reverse ps) body:acc)
            args r ps = let (p,end) = parseTypeAtom r in args end (p:ps)
        in if strEq n name then args more [] else dieLoc l "wrong type family equation name"
      rules r _ = parseErr r "expected a type family equation"
      result k r =
        let (eqs,end) = rules (skipSemis (expectLBrace r)) []
        in (DStatic loc name vs k eqs,end)
  in if null vs || not (all isIndexBinder vs) then dieLoc loc "type family requires kinded parameters"
     else case rest of
       Token _ TkDColon : more ->
         case parseIndexKind more of
           (k,Token _ TkWhere : r) -> result k r
           _ -> parseErr more "expected a type family result kind and where"
       _ -> parseErr rest "expected a type family result kind and where"
parseTypeDecl loc (Token _ (TkCon nm) : r) =
  let (vs, r1) = parseTyVars r []
  in case r1 of
       (Token _ TkDColon : Token _ (TkCon k) : Token _ TkEq : r2) | strEq k "Row" ->
         let (row, r3) = parseEffectRowDecl r2
         in (DType loc nm vs row, r3)
       (Token _ TkDColon : Token kl _ : _) ->
         dieLoc kl "type synonym kind signature only supports ':: Row'"
       (Token _ TkEq : r2) ->
         let (ty, r3) = parseType r2
         in (DType loc nm vs ty, r3)
       _ -> parseErr r1 "expected '=' in type synonym declaration"
parseTypeDecl _ ts = parseErr ts "expected type constructor name after 'type'"

parseForeignEntity :: Str -> Str -> Str
parseForeignEntity ent defName =
  let trim s =
        let n = strLen s
            goL i = if i < n && (strAt s i == ' ' || strAt s i == '\t') then goL (i + 1) else i
            goR i = if i > 0 && (strAt s (i - 1) == ' ' || strAt s (i - 1) == '\t') then goR (i - 1) else i
            a = goL 0
            b = goR n
        in if a >= b then "" else strSlice s a (b - a)
      t = trim ent
  in if strNull t then defName
     else if strEq t "dynamic" || strEq t "wrapper" then t
     else
       -- Strip optional "static" and/or "header.h" prefix, keeping final token (possibly "&sym")
       let sp = strLastIndexOf ' ' t
       in if sp >= 0 then
            let tailTok = trim (strDrop (sp + 1) t)
            in if strNull tailTok then defName
               else if strEq tailTok "&" then strAppend "&" defName
               else tailTok
          else if strEq t "&" then strAppend "&" defName
          else t

parseForeignDecl :: SLoc -> [Token] -> (Decl, [Token])
parseForeignDecl loc ts =
  case ts of
    (Token _ TkImport : Token _ (TkVar conv) : r0) ->
      let r1 = case r0 of
                 (Token _ (TkVar s) : rr) | strEq s "safe" || strEq s "unsafe" -> rr
                 _ -> r0
          (entRaw, r2) =
            case r1 of
              (Token _ (TkStr s) : rr) -> (s, rr)
              _                        -> ("", r1)
      in case tryParseVarName r2 of
           Just (_, nm, Token _ TkDColon : r3) ->
             let (pty, r4) = parseType r3
                 ent = parseForeignEntity entRaw nm
             in (DForeignImport loc conv ent nm pty, r4)
           _ -> parseErr r2 "expected 'name :: Type' in foreign import declaration"
    (Token _ (TkVar kw) : Token _ (TkVar conv) : r0) | strEq kw "export" ->
      let (cnameRaw, r1) =
            case r0 of
              (Token _ (TkStr s) : rr) -> (s, rr)
              _                        -> ("", r0)
      in case tryParseVarName r1 of
           Just (_, nm, Token _ TkDColon : r2) ->
             let (pty, r3) = parseType r2
                 cname = if strNull cnameRaw then nm else cnameRaw
             in (DForeignExport loc conv cname nm pty, r3)
           _ -> parseErr r1 "expected 'name :: Type' in foreign export declaration"
    _ -> parseErr ts "expected 'import' or 'export' after 'foreign'"

parseDefaultDecl :: SLoc -> [Token] -> (Decl, [Token])
parseDefaultDecl loc (Token _ TkLParen : Token _ TkRParen : r) = (DDefault loc [], r)
parseDefaultDecl loc (Token _ TkLParen : r) =
  let go ts acc =
        let (t, r1) = parseType ts
            acc1 = t : acc
        in case r1 of
             (Token _ TkComma : r2)  -> go r2 acc1
             (Token _ TkRParen : r2) -> (DDefault loc (reverse acc1), r2)
             _                       -> parseErr r1 "expected ',' or ')' in default declaration"
  in go r []
parseDefaultDecl _ ts = parseErr ts "expected '(' after 'default'"

parseOptDataContext :: [Token] -> ([PConstraint], [Token])
parseOptDataContext ts0 =
  if hasTopDArrow ts0 then
    if isParenContext ts0 then
      case ts0 of
        (Token _ TkLParen : r) ->
          let (cs, r1) = parseConstraintList r []
          in case r1 of
               (Token _ TkDArrow : r2) -> (cs, r2)
               _                       -> parseErr r1 "expected '=>' after datatype context"
        _ -> ([], ts0)
    else
      let (c, r1) = parseOneConstraint ts0
      in case r1 of
           (Token _ TkDArrow : r2) -> ([c], r2)
           _                       -> parseErr r1 "expected '=>' after datatype context"
  else ([], ts0)

parseIndexKind :: [Token] -> (Str,[Token])
parseIndexKind ts =
  let atom (Token _ TkLBrack : r) =
        let (k,end) = parseIndexKind r in (applyKind "[]" k,expectRBrack end)
      atom (Token _ TkLParen : r) =
        let (k,end) = parseIndexKind r
        in case end of
             Token _ TkComma : more ->
               let (other,rest) = parseIndexKind more
               in (kindApp "$pair" [k,other],expectRParen rest)
             _ -> (k,expectRParen end)
      atom (Token _ (TkVar k) : r) | kindParameter k = (k,r)
      atom (Token _ (TkCon k) : r) = (k,r)
      atom (Token _ (TkQCon m k) : r) = (qualName m k,r)
      atom rest = parseErr rest "expected index kind"
      apply h args rest = case rest of
        Token _ TkRArrow : r ->
          let (result,end) = parseIndexKind r
          in (kindApp "$arrow" [kindApp h (reverse args),result],end)
        Token _ TkRParen : _ -> (kindApp h (reverse args),rest)
        Token _ TkRBrack : _ -> (kindApp h (reverse args),rest)
        Token _ TkWhere : _ -> (kindApp h (reverse args),rest)
        Token _ TkComma : _ -> (kindApp h (reverse args),rest)
        _ -> let (k,end) = atom rest in apply h (k:args) end
      (h,more) = atom ts
  in apply h [] more

parseBinders :: [Token] -> [Str] -> ([Str], [Token])
parseBinders (Token _ (TkVar v) : r) acc = parseBinders r (v : acc)
parseBinders (Token _ TkLParen : Token _ (TkVar v) : Token _ TkDColon : more) acc =
  let (k,end) = parseIndexKind more
      b = if strEq k "Nat" then strAppend "$nat:" v else strConcat ["$tag:",k,":",v]
  in parseBinders (expectRParen end) (b:acc)
parseBinders ts acc = (reverse acc, ts)

parseIndexedCons :: [Token] -> [ConDecl] -> ([ConDecl], [Token])
parseIndexedCons (Token _ TkRBrace : r) acc = (reverse acc, r)
parseIndexedCons (Token l (TkCon c) : Token _ TkDColon : r) acc =
  let (t, rest) = parseType r
  in parseIndexedCons (expectSemiOrEnd rest) (IndexedCon l c t : acc)
parseIndexedCons ts _ = parseErr ts "expected indexed constructor signature"

parseDataDecl :: SLoc -> [Token] -> (Decl, [Token])
parseDataDecl loc ts0 =
  let (dctx, ts1) = parseOptDataContext ts0
  in case ts1 of
       (Token _ (TkCon nm) : r) ->
         let (vs, r1) = parseBinders r []
             (cons, r2) =
               case r1 of
                 (Token _ TkWhere : body) | any isIndexBinder vs ->
                   parseIndexedCons (skipSemis (expectLBrace body)) []
                 _ | any isIndexBinder vs -> parseErr r1 "indexed data requires 'where' and constructor signatures"
                 (Token _ TkEq : rEq) -> parseConDecls rEq []
                 _                    -> ([], r1)
             (ds, r3) = parseOptDeriving r2
         in (DData loc dctx nm vs cons ds, r3)
       _ -> parseErr ts1 "expected type constructor name after 'data'"

parseConDecls :: [Token] -> [ConDecl] -> ([ConDecl], [Token])
parseConDecls ts acc =
  let (c, ts1) = parseConDecl ts
      acc1 = c : acc
  in case ts1 of
       (Token _ TkPipe : r) -> parseConDecls r acc1
       _                    -> (reverse acc1, ts1)

parseFieldNames :: [Token] -> [Str] -> ([Str], [Token])
parseFieldNames (Token _ (TkVar v) : r) acc =
  case r of
    (Token _ TkComma : r1) -> parseFieldNames r1 (v : acc)
    _                      -> (reverse (v : acc), r)
parseFieldNames (Token _ TkLParen : Token _ (TkSym s) : Token _ TkRParen : r) acc =
  case r of
    (Token _ TkComma : r1) -> parseFieldNames r1 (s : acc)
    _                      -> (reverse (s : acc), r)
parseFieldNames ts _ = parseErr ts "expected record field name"

parseFieldDecls :: [Token] -> [(Maybe Str, PType)] -> [Str] -> ([(Maybe Str, PType)], [Token])
parseFieldDecls (Token _ TkRBrace : r) acc _ = (reverse acc, r)
parseFieldDecls ts acc seen =
  let loc = peekLoc ts
      (nms, ts1) = parseFieldNames ts []
      ts2 = case ts1 of
              (Token _ TkDColon : r) -> r
              _                      -> parseErr ts1 "expected '::' in record field declaration"
      ts3 = case ts2 of
              (Token _ (TkSym s) : r) -> if strEq s "!" then r else ts2
              _                       -> ts2
      (fty, ts4) = parseType ts3
      addField (a, s) nm =
        if elemStr nm s then dieLoc loc (strAppend "duplicate field in constructor: " nm)
        else ((Just nm, fty) : a, nm : s)
      (acc1, seen1) = foldl addField (acc, seen) nms
  in case ts4 of
       (Token _ TkComma : Token _ TkRBrace : r) -> (reverse acc1, r)
       (Token _ TkComma : r)                    -> parseFieldDecls r acc1 seen1
       (Token _ TkRBrace : r)                   -> (reverse acc1, r)
       _ -> parseErr ts4 "expected ',' or '}' in record field declaration"

hasInfixConOp :: [Token] -> Bool
hasInfixConOp ts0 =
  let go _ [] = False
      go d (Token _ k : r) =
        if d == 0 then
          case k of
            TkConSym _ -> True
            TkBacktick ->
              case r of
                (Token _ (TkCon _) : Token _ TkBacktick : _) -> True
                _ -> False
            TkPipe     -> False
            TkDeriving -> False
            TkSemi     -> False
            TkRBrace   -> False
            TkLBrace   -> False
            TkEOF      -> False
            TkLParen   -> go 1 r
            TkLBrack   -> go 1 r
            _          -> go 0 r
        else
          case k of
            TkLParen -> go (d + 1) r
            TkLBrack -> go (d + 1) r
            TkRParen -> go (d - 1) r
            TkRBrack -> go (d - 1) r
            TkEOF    -> False
            _        -> go d r
  in go 0 ts0

stripBang :: [Token] -> [Token]
stripBang ts@(Token _ (TkSym s) : r) = if strEq s "!" then r else ts
stripBang ts = ts

parseConDecl :: [Token] -> (ConDecl, [Token])
parseConDecl ts =
  if hasInfixConOp ts then
    let (lhsTy, r1) = parseTypeApp (stripBang ts)
        (oloc, op, r2) =
          case r1 of
            (Token l (TkConSym s) : rr) -> (l, s, rr)
            (Token l TkBacktick : Token _ (TkCon c) : Token _ TkBacktick : rr) -> (l, c, rr)
            _ -> parseErr r1 "expected infix constructor operator"
        (rhsTy, r3) = parseTypeApp (stripBang r2)
    in (ConDecl oloc op [(Nothing, lhsTy), (Nothing, rhsTy)] False True, r3)
  else
    case ts of
      (Token loc (TkCon nm) : r) ->
        case r of
          (Token _ TkLBrace : r1) ->
            let (fields, r2) = parseFieldDecls r1 [] []
            in (ConDecl loc nm fields True False, r2)
          _ ->
            let (fields, r1) = parseConFields r []
            in (ConDecl loc nm (map (\t -> (Nothing, t)) fields) False False, r1)
      _ -> parseErr ts "expected data constructor name"

parseConFields :: [Token] -> [PType] -> ([PType], [Token])
parseConFields ts acc =
  let ts1 = case ts of
              (Token _ (TkSym s) : r) -> if strEq s "!" then r else ts
              _                       -> ts
  in if canStartTypeAtom ts1
     then let (t, ts2) = parseTypeAtom ts1
          in parseConFields ts2 (t : acc)
     else (reverse acc, ts)

parseNewtypeDecl :: SLoc -> [Token] -> (Decl, [Token])
parseNewtypeDecl loc ts0 =
  let (dctx, ts1) = parseOptDataContext ts0
  in case ts1 of
       (Token _ (TkCon nm) : r) ->
         let (vs, r1) = parseBinders r []
         in case r1 of
              (Token _ TkEq : Token cloc (TkCon cnm) : r2) ->
                case r2 of
                  (Token _ TkLBrace : r2b) ->
                    let (fields, r3) = parseFieldDecls r2b [] []
                        (ds, r4) = parseOptDeriving r3
                    in if length fields /= 1
                       then dieLoc cloc "newtype must have exactly one field"
                       else (DNewtype loc dctx nm vs (ConDecl cloc cnm fields True False) ds, r4)
                  _ ->
                    let r2' = case r2 of
                                (Token _ (TkSym s) : rr) -> if strEq s "!" then rr else r2
                                _                        -> r2
                        (fty, r3) = parseTypeAtom r2'
                        (ds, r4) = parseOptDeriving r3
                    in (DNewtype loc dctx nm vs (ConDecl cloc cnm [(Nothing, fty)] False False) ds, r4)
              _ -> parseErr r1 "expected '= Con Type' in newtype declaration"
       _ -> parseErr ts1 "expected type constructor name after 'newtype'"

parseOptDeriving :: [Token] -> (Deriving, [Token])
parseOptDeriving (Token _ TkDeriving : ts) =
  let name (Token l (TkCon c) : r) = ((l, QName Nothing c), r)
      name (Token l (TkQCon m c) : r) = ((l, QName (Just m) c), r)
      name r = parseErr r "expected class name in deriving clause"
      names r acc =
        case name r of
          (entry, Token _ TkComma : more) -> names more (entry : acc)
          (entry, end) -> (reverse (entry : acc), expectRParen end)
  in case ts of
       Token _ TkLParen : Token _ TkRParen : r -> ([], r)
       Token _ TkLParen : r -> names r []
       _ -> case name ts of { (entry, r) -> ([entry], r) }
parseOptDeriving ts = ([], ts)

-- Try to parse a var name (x or (op))
tryParseVarName :: [Token] -> Maybe (SLoc, Str, [Token])
tryParseVarName (Token loc (TkVar v) : r) = Just (loc, v, r)
tryParseVarName (Token loc TkLParen : Token _ (TkSym s) : Token _ TkRParen : r) = Just (loc, s, r)
tryParseVarName _ = Nothing

-- Try to parse an unqualified varop (sym or `var`)
tryParseVarOp :: [Token] -> Maybe (SLoc, Str, [Token])
tryParseVarOp (Token loc (TkSym s) : r) = Just (loc, s, r)
tryParseVarOp (Token loc TkBacktick : Token _ (TkVar s) : Token _ TkBacktick : r) = Just (loc, s, r)
tryParseVarOp _ = Nothing

-- Check whether next token is a conop (: or `Con`)
isConOpNext :: [Token] -> Bool
isConOpNext (Token _ (TkConSym _) : _)                                = True
isConOpNext (Token _ (TkQConSym _ _) : _)                             = True
isConOpNext (Token _ TkBacktick : Token _ (TkCon _) : _)              = True
isConOpNext (Token _ TkBacktick : Token _ (TkQCon _ _) : _)           = True
isConOpNext _                                                         = False

parseSigNames :: [Str] -> [Token] -> ([Str], [Token])
parseSigNames acc (Token _ TkComma : r) =
  case tryParseVarName r of
    Just (_, v, r1) -> parseSigNames (v : acc) r1
    Nothing         -> parseErr r "expected variable name in type signature"
parseSigNames acc (Token _ TkDColon : r) = (reverse acc, r)
parseSigNames _ ts = parseErr ts "expected '::' or ',' in type signature"

parseValOrSigDecl :: [Token] -> (Decl, [Token])
parseValOrSigDecl ts =
  let loc0 = peekLoc ts
  in case tryParseVarName ts of
       Just (vloc, v, r1) ->
         case r1 of
           (Token _ TkDColon : rTy) ->
             let (ctx, ty, rEnd) = parseQualifiedType rTy
             in (DSig vloc [v] ctx ty, rEnd)
           (Token _ TkComma : _) ->
             let (nms, rTy) = parseSigNames [v] r1
                 (ctx, ty, rEnd) = parseQualifiedType rTy
             in (DSig vloc nms ctx ty, rEnd)
           (Token _ TkEq : _) ->
             let (rhs, rEnd) = parseRhs True r1
             in (DEqn vloc v [] rhs, rEnd)
           (Token _ TkPipe : _) ->
             let (rhs, rEnd) = parseRhs True r1
             in (DEqn vloc v [] rhs, rEnd)
           (Token _ TkAt : _) ->
             parsePatOrInfixEqn ts
           _ ->
             if isConOpNext r1
             then parsePatOrInfixEqn ts
             else case tryParseVarOp r1 of
                    Just (oloc, op, r2) ->
                      let (p2, r3) = parsePat r2
                          (rhs, r4) = parseRhs True r3
                      in (DEqn oloc op [PVar vloc v, p2] rhs, r4)
                    Nothing ->
                      let (pats, r2) = parseArgPats r1 []
                          (rhs, r3)  = parseRhs True r2
                      in (DEqn vloc v pats rhs, r3)
       Nothing ->
         parsePatOrInfixEqn ts

parsePatOrInfixEqn :: [Token] -> (Decl, [Token])
parsePatOrInfixEqn ts =
  case ts of
    (Token loc TkLParen : r) ->
      case r of
        (Token _ TkRParen : _) -> parsePatOrInfixEqnStd ts
        _ ->
          let (p1, r1) = parsePat r
          in case tryParseVarOp r1 of
               Just (oloc, op, r2) ->
                 -- Parenthesized infix function LHS: (f . g) x = ...
                 let (p2, r3) = parsePat r2
                     r4 = expectRParen r3
                     (extraPats, r5) = parseArgPats r4 []
                     (rhs, r6) = parseRhs True r5
                 in (DEqn oloc op (p1 : p2 : extraPats) rhs, r6)
               Nothing ->
                 -- Finish parenthesized pattern and check for outer infix varop or '='
                 let (lhs0, r2) =
                       case r1 of
                         (Token _ TkRParen : rr) -> (PParen loc p1, rr)
                         (Token _ TkDColon : rr) ->
                           let (ty, rr1) = parseType rr
                           in (PSig loc p1 ty, expectRParen rr1)
                         (Token _ TkComma : rr) ->
                           let (ps, rr1) = parsePatList rr [p1]
                           in (PTuple loc ps, expectRParen rr1)
                         _ -> parseErr r1 "expected ')' or ',' in pattern"
                     (cops, r3) = parsePatOps r2 []
                     lhs = if null cops then lhs0 else PInfixChain loc lhs0 cops
                 in finishPatOrInfixEqn loc lhs r3
    _ -> parsePatOrInfixEqnStd ts

parsePatOrInfixEqnStd :: [Token] -> (Decl, [Token])
parsePatOrInfixEqnStd ts =
  let loc0 = peekLoc ts
      (p1, r1) = parsePat ts
  in finishPatOrInfixEqn loc0 p1 r1

finishPatOrInfixEqn :: SLoc -> Pat -> [Token] -> (Decl, [Token])
finishPatOrInfixEqn loc0 p1 r1 =
  case tryParseVarOp r1 of
    Just (oloc, op, r2) ->
      let (p2, r3) = parsePat r2
          (rhs, r4) = parseRhs True r3
      in (DEqn oloc op [p1, p2] rhs, r4)
    Nothing ->
      let (rhs, r2) = parseRhs True r1
      in (DPatBind loc0 p1 rhs, r2)

parseArgPats :: [Token] -> [Pat] -> ([Pat], [Token])
parseArgPats ts acc =
  case ts of
    (Token _ TkEq   : _) -> (reverse acc, ts)
    (Token _ TkPipe : _) -> (reverse acc, ts)
    _ ->
      if canStartAPat ts
      then let (p, ts1) = parseAPat ts
           in parseArgPats ts1 (p : acc)
      else (reverse acc, ts)

-- parseRhs isEq: True for '=' (Decl), False for '->' (Case Alt)
parseRhs :: Bool -> [Token] -> (Rhs, [Token])
parseRhs isEq ts =
  let loc = peekLoc ts
      (grhss, ts1) =
        case ts of
          (Token _ TkPipe : _) -> parseGuardedRhss isEq ts []
          _ ->
            let tsSep = expectRhsSep isEq ts
                (e, ts2) = parseExpr tsSep
            in ([GuardedRhs loc [] e], ts2)
      (wheres, ts2) =
        case ts1 of
          (Token _ TkWhere : r) -> parseDeclBlock r
          _                     -> ([], ts1)
  in (Rhs loc grhss wheres, ts2)

expectRhsSep :: Bool -> [Token] -> [Token]
expectRhsSep True  (Token _ TkEq     : r) = r
expectRhsSep False (Token _ TkRArrow : r) = r
expectRhsSep True  ts                     = parseErr ts "expected '='"
expectRhsSep False ts                     = parseErr ts "expected '->'"

parseGuardedRhss :: Bool -> [Token] -> [GuardedRhs] -> ([GuardedRhs], [Token])
parseGuardedRhss isEq (Token loc TkPipe : r) acc =
  let (gs, r1) = parseGuardConds r []
      r2 = expectRhsSep isEq r1
      (body, r3) = parseExpr r2
  in parseGuardedRhss isEq r3 (GuardedRhs loc gs body : acc)
parseGuardedRhss _ ts acc = (reverse acc, ts)

-- MultiWayIf guards: stop when a subsequent '|' is dedented to the left of the
-- opening '|' column so nested `if | ... -> if | ...` does not steal outer guards.
parseMultiIfGrhss :: Int -> [Token] -> [GuardedRhs] -> ([GuardedRhs], [Token])
parseMultiIfGrhss minCol ts@(Token loc@(SLoc _ _ col) TkPipe : r) acc =
  if not (null acc) && col < minCol
  then (reverse acc, ts)
  else
    let (gs, r1) = parseGuardConds r []
        r2 = expectRhsSep False r1
        (body, r3) = parseExpr r2
    in parseMultiIfGrhss minCol r3 (GuardedRhs loc gs body : acc)
parseMultiIfGrhss _ ts acc = (reverse acc, ts)

isQualBind :: [Token] -> Bool
isQualBind ts =
  let go _ [] = False
      go d (Token _ k : r) =
        if d == 0 then
          case k of
            TkLArrow    -> True
            TkComma     -> False
            TkEq        -> False
            TkRArrow    -> False
            TkPipe      -> False
            TkRBrack    -> False
            TkSemi      -> False
            TkRBrace    -> False
            TkEOF       -> False
            TkDo        -> False
            TkCase      -> False
            TkIf        -> False
            TkLet       -> False
            TkBackslash -> False
            TkOf        -> False
            TkLParen    -> go 1 r
            TkLBrack    -> go 1 r
            TkLBrace    -> go 1 r
            _           -> go 0 r
        else
          case k of
            TkLParen -> go (d + 1) r
            TkLBrack -> go (d + 1) r
            TkLBrace -> go (d + 1) r
            TkRParen -> go (d - 1) r
            TkRBrack -> go (d - 1) r
            TkRBrace -> go (d - 1) r
            TkEOF    -> False
            _        -> go d r
  in go 0 ts

parseQualStmt :: [Token] -> (Stmt, [Token])
parseQualStmt (Token loc TkLet : r) =
  let (ds, r1) = parseDeclBlock r
  in case r1 of
       (Token _ TkIn : r2) ->
         let (body, r3) = parseExpr r2
         in (SExpr loc (ELet loc ds body), r3)
       _ -> (SLet loc ds, r1)
parseQualStmt ts =
  let loc = peekLoc ts
  in if isQualBind ts
     then let (p, ts1) = parsePat ts
              ts2 = case ts1 of
                      (Token _ TkLArrow : r) -> r
                      _                      -> parseErr ts1 "expected '<-' in pattern guard or generator"
              (e, ts3) = parseExpr ts2
          in (SBind loc p e, ts3)
     else let (e, ts1) = parseExpr ts
          in (SExpr loc e, ts1)

parseGuardConds :: [Token] -> [Stmt] -> ([Stmt], [Token])
parseGuardConds ts acc =
  let (st, ts1) = parseQualStmt ts
      acc1 = st : acc
  in case ts1 of
       (Token _ TkComma : r) -> parseGuardConds r acc1
       _                     -> (reverse acc1, ts1)

-- =========================================================================
-- Types
-- =========================================================================

canStartTypeAtom :: [Token] -> Bool
canStartTypeAtom (Token _ (TkSym "'") : _) = True
canStartTypeAtom (Token _ (TkInt _) : _) = True
canStartTypeAtom (Token _ (TkBigInt _) : _) = True
canStartTypeAtom (Token _ (TkVar _)    : _) = True
canStartTypeAtom (Token _ (TkCon _)    : _) = True
canStartTypeAtom (Token _ (TkQCon _ _) : _) = True
canStartTypeAtom (Token _ TkLParen     : _) = True
canStartTypeAtom (Token _ TkLBrack     : _) = True
canStartTypeAtom _                          = False

stripForallPrefix :: [Token] -> Maybe (SLoc, [Str], [Token])
stripForallPrefix (Token loc (TkVar v) : r) | strEq v "forall" =
  case parseBinders r [] of
    (vs, Token _ (TkSym s) : rs) | strEq s "." -> Just (loc, vs, rs)
    _ -> Nothing
stripForallPrefix _ = Nothing

hasTopDArrow :: [Token] -> Bool
hasTopDArrow ts0 =
  let go _ [] = False
      go d (Token _ k : r) =
        if d == 0 then
          case k of
            TkDArrow -> True
            TkWhere  -> False
            TkEq     -> False
            TkPipe   -> False
            TkSemi   -> False
            TkRBrace -> False
            TkRParen -> False
            TkRBrack -> False
            TkComma  -> False
            TkEOF    -> False
            TkLParen -> go 1 r
            TkLBrack -> go 1 r
            TkLBrace -> go 1 r
            _        -> go 0 r
        else
          case k of
            TkLParen -> go (d + 1) r
            TkLBrack -> go (d + 1) r
            TkLBrace -> go (d + 1) r
            TkRParen -> go (d - 1) r
            TkRBrack -> go (d - 1) r
            TkRBrace -> go (d - 1) r
            TkEOF    -> False
            _        -> go d r
  in go 0 ts0

isParenQualType :: [Token] -> Bool
isParenQualType (Token _ TkLParen : r0) =
  let go _ _ [] = False
      go d seenArr (Token _ k : r) =
        if d == 1 then
          case k of
            TkDArrow -> go 1 True r
            TkRParen ->
              if not seenArr then False
              else case r of { (Token _ TkRArrow : _) -> False; _ -> True }
            TkLParen -> go 2 seenArr r
            TkLBrack -> go 2 seenArr r
            TkLBrace -> go 2 seenArr r
            TkEOF    -> False
            _        -> go 1 seenArr r
        else
          case k of
            TkLParen -> go (d + 1) seenArr r
            TkLBrack -> go (d + 1) seenArr r
            TkLBrace -> go (d + 1) seenArr r
            TkRParen -> go (d - 1) seenArr r
            TkRBrack -> go (d - 1) seenArr r
            TkRBrace -> go (d - 1) seenArr r
            TkEOF    -> False
            _        -> go d seenArr r
  in go 1 False r0
isParenQualType _ = False

isParenContext :: [Token] -> Bool
isParenContext (Token _ TkLParen : r0) =
  let go _ [] = False
      go d (Token _ k : r) =
        if d == 1 then
          case k of
            TkRParen -> case r of { (Token _ TkDArrow : _) -> True; _ -> False }
            TkLParen -> go 2 r
            TkLBrack -> go 2 r
            TkLBrace -> go 2 r
            TkEOF    -> False
            _        -> go 1 r
        else
          case k of
            TkLParen -> go (d + 1) r
            TkLBrack -> go (d + 1) r
            TkLBrace -> go (d + 1) r
            TkRParen -> go (d - 1) r
            TkRBrack -> go (d - 1) r
            TkRBrace -> go (d - 1) r
            TkEOF    -> False
            _        -> go d r
  in go 1 r0
isParenContext _ = False

parseOneConstraint :: [Token] -> (PConstraint, [Token])
parseOneConstraint (Token loc (TkCon "Subset") : r) =
  let (r1, ts1) = parseEffectRow r
      (r2, ts2) = parseEffectRow ts1
  in (PConstraint loc (QName Nothing "$Subset") [r1, r2], ts2)
parseOneConstraint (Token loc (TkCon "Has") : r) =
  let (lbl, ts1) = parseEffectLabel r
      (row, ts2) = parseEffectRow ts1
  in (PConstraint loc (QName Nothing "$Has") [lbl, row], ts2)
parseOneConstraint (Token loc (TkCon "Lacks") : r) =
  let (lbl, ts1) = parseEffectLabel r
      (row, ts2) = parseEffectRow ts1
  in (PConstraint loc (QName Nothing "$Lacks") [lbl, row], ts2)
parseOneConstraint ts =
  let (t1, r1) = parseType ts
  in case r1 of
       (Token loc (TkSym op) : r2) | elemStr op ["<", "<=", ">", ">=", "=="] ->
         let (t2, r3) = parseIndexSum r2
         in (PConstraint loc (QName Nothing "$index") [PTArith loc op t1 t2], r3)
       (Token loc TkTilde : r2) ->
         let (t2, r3) = parseType r2
         in (PConstraint loc (QName Nothing "~") [t1, t2], r3)
       _ ->
         case peelPTypeApp t1 [] of
           (PTCon l cls, args) ->
             if null args then dieLoc l "expected at least one type argument in constraint"
             else (PConstraint l cls args, r1)
           _ -> dieLoc (ptypeLoc t1) "expected a class constraint"

parseConstraintList :: [Token] -> [PConstraint] -> ([PConstraint], [Token])
parseConstraintList (Token _ TkRParen : r) acc = (reverse acc, r)
parseConstraintList ts acc =
  let (c, r1) = parseOneConstraint ts
      acc1 = c : acc
  in case r1 of
       (Token _ TkComma : r2)  -> parseConstraintList r2 acc1
       (Token _ TkRParen : r2) -> (reverse acc1, r2)
       _                       -> parseErr r1 "expected ',' or ')' in constraint list"

-- Keep mathematical predicates out of the class instance resolver. The
-- marker used by parseOneConstraint cannot be a source class name.
startsDependent :: [Token] -> Bool
startsDependent (Token _ (TkVar kw) : Token _ TkLParen : Token _ (TkVar _) : Token _ TkDColon : _) =
  strEq kw "foreach" || strEq kw "some"
startsDependent _ = False

parseQualifiedType :: [Token] -> ([PConstraint], PType, [Token])
parseQualifiedType ts0 =
  case stripForallPrefix ts0 of
    Just (l, vs, r) ->
      let (ctx, ty, rest) = parseQualifiedType r
      in (ctx, if any isIndexBinder vs then PTForall l vs [] ty else ty, rest)
    Nothing ->
      if startsDependent ts0 then
        let (t, r) = parseType ts0 in ([], t, r)
      else if isParenQualType ts0 && not (hasTopDArrow ts0) then
        case ts0 of
          (Token _ TkLParen : r) ->
            let (ctx, body, r1) = parseQualifiedType r
            in (ctx, body, expectRParen r1)
          _ -> parseErr ts0 "expected '('"
      else if hasTopDArrow ts0 then
        let (ctx1, rAfter) =
              if isParenContext ts0 then
                case ts0 of
                  (Token _ TkLParen : r) ->
                    let (cs, r1) = parseConstraintList r []
                    in case r1 of
                         (Token _ TkDArrow : r2) -> (cs, r2)
                         _                       -> parseErr r1 "expected '=>' after constraint context"
                  _ -> parseErr ts0 "expected '('"
              else
                let (c, r1) = parseOneConstraint ts0
                in case r1 of
                     (Token _ TkDArrow : r2) -> ([c], r2)
                     _                       -> parseErr r1 "expected '=>' after constraint"
            (ctx2, body, end) = parseQualifiedType rAfter
            split (PConstraint _ (QName Nothing "$index") [p]) (ps,cs) = (p:ps,cs)
            split c (ps,cs) = (ps,c:cs)
            (preds,classes) = foldr split ([],ctx2) ctx1
            ty = case preds of { [] -> body; p:_ -> PTRequire (ptypeLoc p) preds body }
        in (classes, ty, end)
      else
        let (ty, rest) = parseType ts0
        in ([], ty, rest)

parseType :: [Token] -> (PType, [Token])
parseType (Token l (TkVar kw) : Token _ TkLParen : Token _ (TkVar v) : Token _ TkDColon : r)
  | strEq kw "foreach" || strEq kw "some" =
  let (dom, rest) = parseTypeAtom r
      piBinder = strEq kw "foreach"
      body ts =
        let (ctx, t, end) = parseQualifiedType ts
        in if null ctx then (PTDep l piBinder v dom t, end)
           else dieLoc l "put class constraints before dependent binders"
  in case expectRParen rest of
       Token _ TkRArrow : ts | piBinder -> body ts
       Token _ TkPipe : ts | not piBinder -> body ts
       ts -> parseErr ts (if piBinder then "expected '->' after foreach" else "expected '|' after some")
parseType ts =
  case stripForallPrefix ts of
    Just (loc, vs, r) ->
      let (ctx, body, r1) = parseQualifiedType r
      in (PTForall loc vs ctx body, r1)
    Nothing ->
      let (t1, ts1) = parseIndexSum ts
      in case ts1 of
           (Token loc TkRArrow : r) ->
             let (t2, ts2) = parseType r
             in (PTFun loc t1 t2, ts2)
           _ -> (t1, ts1)

parseIndexSum :: [Token] -> (PType, [Token])
parseIndexSum ts =
  let productOf xs =
        let (a, r) = parseTypeApp xs
            more x (Token l TkBacktick : Token _ (TkVar op) : Token _ TkBacktick : ys) | elemStr op ["div","mod"] =
              let (y, rest) = parseTypeApp ys in more (PTArith l (if strEq op "div" then "/" else "%") x y) rest
            more x (Token l (TkSym op) : ys) | elemStr op ["*","/","%"] =
              let (y, rest) = parseTypeApp ys in more (PTArith l op x y) rest
            more x rest = (x, rest)
        in more a r
      plus x (Token l (TkSym op) : ys) | strEq op "+" || strEq op "-" =
        let (y, rest) = productOf ys in plus (PTArith l op x y) rest
      plus x rest = (x, rest)
      (first, after) = productOf ts
  in case plus first after of
       (a,Token l (TkConSym ":") : more) ->
         let (b,end) = parseIndexSum more in (consIndex l a b,end)
       out -> out

parseTypeApp :: [Token] -> (PType, [Token])
-- Effect must be saturated. A partially applied row constructor could
-- otherwise distinguish instances that share the erased IO representation.
parseTypeApp (Token l (TkCon name) : ts) | strEq name "Effect" =
  let (row, rest) = parseEffectRow ts
      headTy = PTApp l (PTCon l (QName Nothing "$Effect")) row
  in if not (canStartTypeAtom rest) then dieLoc l "Effect requires a row and a result type"
     else let (result, after) = parseTypeAtom rest
          in if canStartTypeAtom after then parseErr after "too many arguments to Effect"
             else (PTApp l headTy result, after)
parseTypeApp ts =
  let (t0, ts1) = parseTypeAtom ts
  in parseTypeAppRest t0 ts1

-- An effect row has its own grammar in the first argument of Effect,
-- in row predicates (Subset/Has/Lacks), and in `type Name :: Row = ...`.
-- Keep ordinary [t], list constructors and user types such as Clock
-- unchanged everywhere else. Canonicalize built-in labels before expansion.
parseEffectLabel :: [Token] -> (PType, [Token])
parseEffectLabel (Token l (TkCon name) : rest) =
  if effectLabelBit name /= 0
  then (PTCon l (QName Nothing (strAppend "$" name)), rest)
  else dieLoc l (strAppend "unknown effect label: " name)
parseEffectLabel ts = parseErr ts "expected an effect capability label"

parseEffectRowDecl :: [Token] -> (PType, [Token])
parseEffectRowDecl ts =
  let (row, rest) = parseEffectRow ts
      l = ptypeLoc row
  in case row of
       PTCon _ (QName Nothing "$Row") -> (row, rest)
       PTApp _ _ _ | isEffectRowPType row -> (row, rest)
       PTApp _ (PTCon _ (QName Nothing "$RowAlias")) _ -> (row, rest)
       _ -> (PTApp l (PTCon l (QName Nothing "$Row")) row, rest)

parseEffectRow :: [Token] -> (PType, [Token])
parseEffectRow (Token loc (TkVar v) : rest) | isLower (strAt v 0) = (PTVar loc v, rest)
parseEffectRow (Token loc (TkCon name) : rest) | not (strEq name "Effect") =
  (PTApp loc (PTCon loc (QName Nothing "$RowAlias")) (PTCon loc (QName Nothing name)), rest)
parseEffectRow (Token loc (TkQCon m name) : rest) =
  (PTApp loc (PTCon loc (QName Nothing "$RowAlias")) (PTCon loc (QName (Just m) name)), rest)
parseEffectRow (Token loc TkLParen : ts) =
  let parseArgs acc (Token _ TkRParen : rest) = (acc, rest)
      parseArgs acc more =
        let (arg, after) = parseEffectRow more
        in parseArgs (PTApp (ptypeLoc arg) acc arg) after
  in case ts of
       Token l (TkCon name) : rest | not (strEq name "Effect") ->
         let (applied, after) = parseArgs (PTCon l (QName Nothing name)) rest
         in (PTApp loc (PTCon loc (QName Nothing "$RowAlias")) applied, after)
       Token l (TkQCon m name) : rest ->
         let (applied, after) = parseArgs (PTCon l (QName (Just m) name)) rest
         in (PTApp loc (PTCon loc (QName Nothing "$RowAlias")) applied, after)
       _ ->
         let (inner, rest) = parseEffectRow ts
         in (inner, expectRParen rest)
parseEffectRow (Token loc TkLBrack : ts) =
  let empty = PTCon loc (QName Nothing "$Row")
      finish mask refs tailVar rest =
        let add prefix name =
              PTApp loc prefix (PTCon loc (QName Nothing (strAppend "$" name)))
            addRef prefix ref =
              PTApp (ptypeLoc ref) prefix (PTApp (ptypeLoc ref) (PTCon (ptypeLoc ref) (QName Nothing "$RowMember")) ref)
            row0 = foldl add empty (effectNamesInMask effectLabelNames mask)
            row1 = foldl addRef row0 (reverse refs)
        in case tailVar of
             Nothing -> (row1, rest)
             Just t -> (if mask == 0 && null refs then t else PTApp loc row1 t, rest)
      step mask refs (Token l (TkCon name) : more) =
        let bit = effectLabelBit name
        in if bit /= 0 then
             let mask1 = orI mask bit
             in case more of
                  Token _ TkComma : r -> step mask1 refs r
                  Token _ TkRBrack : r -> finish mask1 refs Nothing r
                  _ -> parseErr more "expected ',' or ']' in effect row"
           else if strEq name "Effect" then
             dieLoc l "unknown effect label: Effect"
           else
             let ref = PTCon l (QName Nothing name)
             in case more of
                  Token _ TkComma : r -> step mask (ref : refs) r
                  Token _ TkRBrack : r -> finish mask (ref : refs) Nothing r
                  _ -> parseErr more "expected ',' or ']' in effect row"
      step mask refs (Token l (TkQCon m name) : more) =
        let ref = PTCon l (QName (Just m) name)
        in case more of
             Token _ TkComma : r -> step mask (ref : refs) r
             Token _ TkRBrack : r -> finish mask (ref : refs) Nothing r
             _ -> parseErr more "expected ',' or ']' in effect row"
      step mask refs (Token l (TkVar v) : Token _ TkRBrack : r) | isLower (strAt v 0) =
        finish mask refs (Just (PTVar l v)) r
      step _ _ (Token l (TkVar _) : _) = dieLoc l "expected a single lowercase row variable at the end of the effect row"
      step _ _ rest = parseErr rest "expected an effect label or final row variable"
  in case ts of
       Token _ TkRBrack : r -> (empty, r)
       _ -> step 0 [] ts
parseEffectRow ts = parseErr ts "expected an effect row '[...]' or a lowercase row variable"

parseTypeAppRest :: PType -> [Token] -> (PType, [Token])
parseTypeAppRest acc ts =
  if canStartTypeAtom ts
  then let loc = peekLoc ts
           (arg, ts1) = parseTypeAtom ts
       in parseTypeAppRest (PTApp loc acc arg) ts1
  else (acc, ts)

parseTypeAtom :: [Token] -> (PType, [Token])
parseTypeAtom (Token loc (TkSym "'") : Token _ (TkCon c) : r) = (PTTag loc (QName Nothing c),r)
parseTypeAtom (Token loc (TkSym "'") : Token _ (TkQCon m c) : r) = (PTTag loc (QName (Just m) c),r)
parseTypeAtom (Token loc (TkInt n) : r) =
  if n < 0 then dieLoc loc "Nat literal out of range" else (PTNat loc (showInt n), r)
parseTypeAtom (Token loc (TkBigInt s) : r) = (PTNat loc s, r)
parseTypeAtom (Token loc TkUnderscore : r) = (PTWild loc, r)
parseTypeAtom (Token loc (TkVar v) : r)    = (PTVar loc v, r)
parseTypeAtom (Token loc (TkCon c) : _) | strEq c "Effect" =
  dieLoc loc "Effect requires a row and a result type, use parentheses in argument position"
parseTypeAtom (Token loc (TkCon c) : r)    = (PTCon loc (QName Nothing c), r)
parseTypeAtom (Token loc (TkQCon m c) : r) = (PTCon loc (QName (Just m) c), r)
parseTypeAtom (Token loc TkLBrack : Token _ TkRBrack : r) =
  (PTCon loc (QName Nothing "[]"), r)
parseTypeAtom (Token loc TkLBrack : r) =
  let (t, r1) = parseType r
      tailOf (Token _ TkComma : more) =
        let (x,rest) = parseType more
            (xs,end) = tailOf rest
        in (consIndex loc x xs,end)
      tailOf rest = (PTCon loc (QName Nothing "[]"),expectRBrack rest)
  in case r1 of
       Token _ TkComma : _ -> let (xs,end) = tailOf r1 in (consIndex loc t xs,end)
       _ -> (PTList loc t, expectRBrack r1)
parseTypeAtom (Token loc TkLParen : Token _ TkBackslash : r) =
  let bind vs (Token _ (TkVar v) : rest) =
        if elemStr v vs then dieLoc loc "duplicate static lambda parameter" else bind (v:vs) rest
      bind vs (Token _ TkRArrow : rest) | not (null vs) =
        let (body,end) = parseIndexSum rest
        in (foldl (\t v -> PTLam loc v t) body vs,expectRParen end)
      bind _ rest = parseErr rest "expected static lambda parameters and ->"
  in bind [] r
parseTypeAtom (Token loc TkLParen : r) =
  case r of
    (Token _ TkRParen : r1) -> (PTTuple loc [], r1)
    (Token _ TkRArrow : Token _ TkRParen : r1) -> (PTCon loc (QName Nothing "->"), r1)
    (Token _ TkComma : _) ->
      let (k, r1) = countCommas r 0
      in (PTCon loc (QName Nothing (tupleConName (k + 1))), expectRParen r1)
    _ ->
      let (t1, r1) = parseType r
      in case r1 of
           (Token _ TkRParen : r2) -> (t1, r2)
           (Token _ TkComma : r2) ->
             let (tsRest, r3) = parseTypeTupleRest r2 [t1]
             in (PTTuple loc tsRest, expectRParen r3)
           _ -> parseErr r1 "expected ')' or ',' in type"
parseTypeAtom ts = parseErr ts "expected type"

countCommas :: [Token] -> Int -> (Int, [Token])
countCommas (Token _ TkComma : r) k = countCommas r (k + 1)
countCommas ts                    k = (k, ts)

parseTypeTupleRest :: [Token] -> [PType] -> ([PType], [Token])
parseTypeTupleRest ts acc =
  let (t, ts1) = parseType ts
      acc1 = t : acc
  in case ts1 of
       (Token _ TkComma : r) -> parseTypeTupleRest r acc1
       _                     -> (reverse acc1, ts1)

-- =========================================================================
-- Patterns
-- =========================================================================

canStartAPat :: [Token] -> Bool
canStartAPat (Token _ TkUnderscore : _) = True
canStartAPat (Token _ (TkVar _)    : _) = True
canStartAPat (Token _ (TkInt _)    : _) = True
canStartAPat (Token _ (TkBigInt _) : _) = True
canStartAPat (Token _ (TkFloat _)  : _) = True
canStartAPat (Token _ (TkChar _)   : _) = True
canStartAPat (Token _ (TkStr _)    : _) = True
canStartAPat (Token _ (TkCon _)    : _) = True
canStartAPat (Token _ (TkQCon _ _) : _) = True
canStartAPat (Token _ TkLParen     : _) = True
canStartAPat (Token _ TkLBrack     : _) = True
canStartAPat (Token _ TkTilde      : _) = True
canStartAPat (Token _ (TkSym s)    : _) = strEq s "!"
canStartAPat _                          = False

tryParseConOp :: [Token] -> Maybe (SLoc, QName, [Token])
tryParseConOp (Token loc (TkConSym s) : r)    = Just (loc, QName Nothing s, r)
tryParseConOp (Token loc (TkQConSym m s) : r) = Just (loc, QName (Just m) s, r)
tryParseConOp (Token loc TkBacktick : Token _ (TkCon c) : Token _ TkBacktick : r) =
  Just (loc, QName Nothing c, r)
tryParseConOp (Token loc TkBacktick : Token _ (TkQCon m c) : Token _ TkBacktick : r) =
  Just (loc, QName (Just m) c, r)
tryParseConOp _ = Nothing

parsePat :: [Token] -> (Pat, [Token])
parsePat ts =
  let loc = peekLoc ts
      (p0, ts1) = parseConPat ts
      (ops, ts2) = parsePatOps ts1 []
  in if null ops then (p0, ts2)
     else (PInfixChain loc p0 ops, ts2)

parsePatOps :: [Token] -> [(SLoc, QName, Pat)] -> ([(SLoc, QName, Pat)], [Token])
parsePatOps ts acc =
  case tryParseConOp ts of
    Just (oloc, qop, r) ->
      let (p, r1) = parseConPat r
      in parsePatOps r1 ((oloc, qop, p) : acc)
    Nothing -> (reverse acc, ts)

parseRecFieldName :: [Token] -> (SLoc, QName, [Token])
parseRecFieldName (Token loc (TkVar v) : r)    = (loc, QName Nothing v, r)
parseRecFieldName (Token loc (TkQVar m v) : r) = (loc, QName (Just m) v, r)
parseRecFieldName (Token loc TkLParen : Token _ (TkSym s) : Token _ TkRParen : r) = (loc, QName Nothing s, r)
parseRecFieldName (Token loc TkLParen : Token _ (TkQSym m s) : Token _ TkRParen : r) = (loc, QName (Just m) s, r)
parseRecFieldName ts = parseErr ts "expected record field name"

parseRecPatFields :: [Token] -> [(SLoc, QName, Pat)] -> ([(SLoc, QName, Pat)], Bool, [Token])
parseRecPatFields (Token _ TkRBrace : r) acc = (reverse acc, False, r)
parseRecPatFields (Token _ TkDotDot : Token _ TkRBrace : r) acc = (reverse acc, True, r)
parseRecPatFields (Token _ TkDotDot : Token _ TkComma : Token _ TkRBrace : r) acc = (reverse acc, True, r)
parseRecPatFields ts acc =
  let (floc, qf, ts1) = parseRecFieldName ts
      (p, ts3) =
        case ts1 of
          (Token _ TkEq : r) -> parsePat r
          (Token _ TkComma : _) -> (PVar floc (qnameBase qf), ts1)
          (Token _ TkRBrace : _) -> (PVar floc (qnameBase qf), ts1)
          _ -> parseErr ts1 "expected '=', ',', or '}' in record pattern"
      acc1 = (floc, qf, p) : acc
  in case ts3 of
       (Token _ TkComma : Token _ TkRBrace : r) -> (reverse acc1, False, r)
       (Token _ TkComma : r)                    -> parseRecPatFields r acc1
       (Token _ TkRBrace : r)                   -> (reverse acc1, False, r)
       _ -> parseErr ts3 "expected ',' or '}' in record pattern"

parseConPat :: [Token] -> (Pat, [Token])
parseConPat (Token loc TkLParen : Token _ (TkConSym c) : Token _ TkRParen : r) =
  let (args, r1) = parseConPatArgs r []
  in (PCon loc (QName Nothing c) args, r1)
parseConPat (Token loc TkLParen : Token _ (TkQConSym m c) : Token _ TkRParen : r) =
  let (args, r1) = parseConPatArgs r []
  in (PCon loc (QName (Just m) c) args, r1)
parseConPat (Token loc (TkCon c) : r) =
  case r of
    (Token _ TkLBrace : r1) ->
      let (fs, wc, r2) = parseRecPatFields r1 []
      in (PRec loc (QName Nothing c) fs wc, r2)
    _ ->
      let (args, r1) = parseConPatArgs r []
      in (PCon loc (QName Nothing c) args, r1)
parseConPat (Token loc (TkQCon m c) : r) =
  case r of
    (Token _ TkLBrace : r1) ->
      let (fs, wc, r2) = parseRecPatFields r1 []
      in (PRec loc (QName (Just m) c) fs wc, r2)
    _ ->
      let (args, r1) = parseConPatArgs r []
      in (PCon loc (QName (Just m) c) args, r1)
parseConPat (Token loc (TkSym s) : Token _ (TkInt n) : r) =
  if strEq s "-" then (PInt loc (negate n), r)
  else parseErr (Token loc (TkSym s) : r) "unexpected symbol in pattern"
parseConPat (Token loc (TkSym s) : Token _ (TkBigInt num) : r) =
  if strEq s "-" then (PBigInt loc (strAppend "-" num), r)
  else parseErr (Token loc (TkSym s) : r) "unexpected symbol in pattern"
parseConPat (Token loc (TkSym s) : Token _ (TkFloat num) : r) =
  if strEq s "-" then (PFloat loc (strAppend "-" num), r) else dieLoc loc "expected '-' in numeric pattern"
parseConPat ts = parseAPat ts

parseConPatArgs :: [Token] -> [Pat] -> ([Pat], [Token])
parseConPatArgs ts acc =
  if canStartAPat ts
  then let (p, ts1) = parseAPat ts
       in parseConPatArgs ts1 (p : acc)
  else (reverse acc, ts)

parseAPat :: [Token] -> (Pat, [Token])
parseAPat (Token loc TkUnderscore : r) = (PWild loc, r)
parseAPat (Token loc (TkVar v) : Token _ TkAt : r) =
  let (p, r1) = parseAPat r
  in (PAs loc v p, r1)
parseAPat (Token loc (TkVar v) : r) = (PVar loc v, r)
parseAPat (Token loc (TkInt n) : r) = (PInt loc n, r)
parseAPat (Token loc (TkBigInt s) : r) = (PBigInt loc s, r)
parseAPat (Token loc (TkFloat s) : r) = (PFloat loc s, r)
parseAPat (Token loc (TkChar n) : r) = (PChar loc n, r)
parseAPat (Token loc (TkStr s) : r) = (PStr loc s, r)
parseAPat (Token loc (TkCon c) : r) =
  case r of
    (Token _ TkLBrace : r1) ->
      let (fs, wc, r2) = parseRecPatFields r1 []
      in (PRec loc (QName Nothing c) fs wc, r2)
    _ -> (PCon loc (QName Nothing c) [], r)
parseAPat (Token loc (TkQCon m c) : r) =
  case r of
    (Token _ TkLBrace : r1) ->
      let (fs, wc, r2) = parseRecPatFields r1 []
      in (PRec loc (QName (Just m) c) fs wc, r2)
    _ -> (PCon loc (QName (Just m) c) [], r)
parseAPat (Token _ TkTilde : r) = parseAPat r
parseAPat (Token _ (TkSym s) : r) | strEq s "!" = parseAPat r
parseAPat (Token loc TkLBrack : Token _ TkRBrack : r) = (PList loc [], r)
parseAPat (Token loc TkLBrack : r) =
  let (ps, r1) = parsePatList r []
  in (PList loc ps, expectRBrack r1)
parseAPat (Token loc TkLParen : Token _ TkRParen : r) = (PTuple loc [], r)
parseAPat (Token loc TkLParen : Token _ (TkConSym c) : Token _ TkRParen : r) = (PCon loc (QName Nothing c) [], r)
parseAPat (Token loc TkLParen : Token _ (TkQConSym m c) : Token _ TkRParen : r) = (PCon loc (QName (Just m) c) [], r)
parseAPat (Token loc TkLParen : r) =
  let (p1, r1) = parsePat r
  in case r1 of
       (Token _ TkRParen : r2) -> (PParen loc p1, r2)
       (Token _ TkDColon : r2) ->
         let (ty, r3) = parseType r2
         in (PSig loc p1 ty, expectRParen r3)
       (Token _ TkComma : r2) ->
         let (ps, r3) = parsePatList r2 [p1]
         in (PTuple loc ps, expectRParen r3)
       _ -> parseErr r1 "expected ')' or ',' in pattern"
parseAPat ts = parseErr ts "expected pattern"

parsePatList :: [Token] -> [Pat] -> ([Pat], [Token])
parsePatList ts acc =
  let (p, ts1) = parsePat ts
      acc1 = p : acc
  in case ts1 of
       (Token _ TkComma : r) -> parsePatList r acc1
       _                     -> (reverse acc1, ts1)

-- =========================================================================
-- Expressions
-- =========================================================================

canStartAExpr :: [Token] -> Bool
canStartAExpr (Token _ (TkVar _)    : _) = True
canStartAExpr (Token _ (TkQVar _ _) : _) = True
canStartAExpr (Token _ (TkCon _)    : _) = True
canStartAExpr (Token _ (TkQCon _ _) : _) = True
canStartAExpr (Token _ (TkInt _)    : _) = True
canStartAExpr (Token _ (TkBigInt _) : _) = True
canStartAExpr (Token _ (TkFloat _)  : _) = True
canStartAExpr (Token _ (TkChar _)   : _) = True
canStartAExpr (Token _ (TkStr _)    : _) = True
canStartAExpr (Token _ TkPrimitive  : _) = True
canStartAExpr (Token _ TkLParen     : _) = True
canStartAExpr (Token _ TkLBrack     : _) = True
canStartAExpr _                          = False

tryParseInfixOp :: [Token] -> Maybe (SLoc, QName, [Token])
tryParseInfixOp (Token loc (TkSym s) : r)       = Just (loc, QName Nothing s, r)
tryParseInfixOp (Token loc (TkConSym s) : r)    = Just (loc, QName Nothing s, r)
tryParseInfixOp (Token loc (TkQSym m s) : r)    = Just (loc, QName (Just m) s, r)
tryParseInfixOp (Token loc (TkQConSym m s) : r) = Just (loc, QName (Just m) s, r)
tryParseInfixOp (Token loc TkBacktick : Token _ (TkVar v) : Token _ TkBacktick : r) =
  Just (loc, QName Nothing v, r)
tryParseInfixOp (Token loc TkBacktick : Token _ (TkQVar m v) : Token _ TkBacktick : r) =
  Just (loc, QName (Just m) v, r)
tryParseInfixOp (Token loc TkBacktick : Token _ (TkCon c) : Token _ TkBacktick : r) =
  Just (loc, QName Nothing c, r)
tryParseInfixOp (Token loc TkBacktick : Token _ (TkQCon m c) : Token _ TkBacktick : r) =
  Just (loc, QName (Just m) c, r)
tryParseInfixOp _ = Nothing

isRParenNext :: [Token] -> Bool
isRParenNext (Token _ TkRParen : _) = True
isRParenNext _                      = False

parseExpr :: [Token] -> (Expr, [Token])
parseExpr ts =
  let (e, ts1) = parseInfixExpr ts
  in case ts1 of
       (Token loc TkDColon : r) ->
         let (ty, ts2) = parseType r
         in (ESig loc e ty, ts2)
       _ -> (e, ts1)

parseInfixExpr :: [Token] -> (Expr, [Token])
parseInfixExpr ts =
  let loc = peekLoc ts
      (hasNeg, ts0) =
        case ts of
          (Token _ (TkSym s) : r) -> if strEq s "-" then (True, r) else (False, ts)
          _                       -> (False, ts)
      (e0, ts1) = parsePrefixExpr ts0
      (ops, ts2) = parseInfixOps ts1 []
  in if null ops
     then if hasNeg then (ENeg loc e0, ts2) else (e0, ts2)
     else (EInfixChain loc hasNeg e0 ops, ts2)

parseInfixOps :: [Token] -> [(SLoc, QName, Expr)] -> ([(SLoc, QName, Expr)], [Token])
parseInfixOps ts acc =
  case tryParseInfixOp ts of
    Just (oloc, qop, r) ->
      if isRParenNext r
      then (reverse acc, ts)   -- leave trailing op for left section (e op)
      else let (rhs, r1) = parsePrefixExpr r
           in parseInfixOps r1 ((oloc, qop, rhs) : acc)
    Nothing -> (reverse acc, ts)

parsePrefixExpr :: [Token] -> (Expr, [Token])
parsePrefixExpr (Token loc TkBackslash : Token cloc TkCase : r) =
  let r1 = skipSemis (expectLBrace r)
      (alts, r2) = parseAlts r1 []
      r3 = expectRBrace r2
  in (ELam loc [PVar loc "$lcase"] (ECase cloc (EVar cloc (QName Nothing "$lcase")) alts), r3)
parsePrefixExpr (Token loc TkBackslash : r) =
  let (ps, r1) = parseLamPats r []
      r2 = case r1 of
             (Token _ TkRArrow : rr) -> rr
             _                       -> parseErr r1 "expected '->' in lambda"
      (body, r3) = parseExpr r2
  in (ELam loc ps body, r3)
parsePrefixExpr (Token loc TkLet : r) =
  let (ds, r1) = parseDeclBlock r
      r2 = case r1 of
             (Token _ TkIn : rr) -> rr
             _                   -> parseErr r1 "expected 'in' after let block"
      (body, r3) = parseExpr r2
  in (ELet loc ds body, r3)
parsePrefixExpr (Token loc TkIf : r) =
  case r of
    (Token (SLoc _ _ pipeCol) TkPipe : _) ->
      let (grhss, r1) = parseMultiIfGrhss pipeCol r []
      in (EMultiIf loc grhss, r1)
    _ ->
      let (c, r1) = parseExpr r
          r2 = case r1 of
                 (Token _ TkThen : rr) -> rr
                 _                     -> parseErr r1 "expected 'then' in if expression"
          (t, r3) = parseExpr r2
          r4 = case r3 of
                 (Token _ TkElse : rr) -> rr
                 _                     -> parseErr r3 "expected 'else' in if expression"
          (f, r5) = parseExpr r4
      in (EIf loc c t f, r5)
parsePrefixExpr (Token loc TkCase : r) =
  let (scrut, r1) = parseExpr r
      r2 = case r1 of
             (Token _ TkOf : rr) -> rr
             _                   -> parseErr r1 "expected 'of' in case expression"
      r3 = skipSemis (expectLBrace r2)
      (alts, r4) = parseAlts r3 []
      r5 = expectRBrace r4
  in (ECase loc scrut alts, r5)
parsePrefixExpr (Token loc TkDo : r) =
  let r1 = skipSemis (expectLBrace r)
      (stmts, r2) = parseStmts r1 []
      r3 = expectRBrace r2
  in (EDo loc stmts, r3)
parsePrefixExpr ts@(Token loc (TkSym s) : r) =
  if strEq s "-"
  then let (e, r1) = parsePrefixExpr r
       in (ENeg loc e, r1)
  else parseAppExpr ts
parsePrefixExpr ts = parseAppExpr ts

parseLamPats :: [Token] -> [Pat] -> ([Pat], [Token])
parseLamPats ts acc =
  case ts of
    (Token _ TkRArrow : _) ->
      if null acc then parseErr ts "expected at least one pattern in lambda"
      else (reverse acc, ts)
    _ ->
      let (p, ts1) = parseAPat ts
      in parseLamPats ts1 (p : acc)

parseAlts :: [Token] -> [Alt] -> ([Alt], [Token])
parseAlts ts acc =
  let ts1 = skipSemis ts
  in case ts1 of
       (Token _ TkRBrace : _) -> (reverse acc, ts1)
       (Token _ TkEOF : _)    -> (reverse acc, ts1)
       []                     -> (reverse acc, ts1)
       _ ->
         let loc = peekLoc ts1
             (p, ts2) = parsePat ts1
             (Rhs _ grhss wheres, ts3) = parseRhs False ts2
             alt = Alt loc p grhss wheres
         in parseAlts (expectSemiOrEnd ts3) (alt : acc)

-- Lookahead inside a do statement: is there a '<-' at bracket depth 0 before statement end or block keyword?
isBindStmt :: [Token] -> Bool
isBindStmt ts =
  let go _ [] = False
      go d (Token _ k : r) =
        if d == 0 then
          case k of
            TkLArrow    -> True
            TkSemi      -> False
            TkRBrace    -> False
            TkEOF       -> False
            TkDo        -> False
            TkCase      -> False
            TkIf        -> False
            TkLet       -> False
            TkBackslash -> False
            TkOf        -> False
            TkLParen    -> go 1 r
            TkLBrack    -> go 1 r
            TkLBrace    -> go 1 r
            _           -> go 0 r
        else
          case k of
            TkLParen -> go (d + 1) r
            TkLBrack -> go (d + 1) r
            TkLBrace -> go (d + 1) r
            TkRParen -> go (d - 1) r
            TkRBrack -> go (d - 1) r
            TkRBrace -> go (d - 1) r
            TkEOF    -> False
            _        -> go d r
  in go 0 ts

parseStmts :: [Token] -> [Stmt] -> ([Stmt], [Token])
parseStmts ts acc =
  let ts1 = skipSemis ts
  in case ts1 of
       (Token _ TkRBrace : _) -> (reverse acc, ts1)
       (Token _ TkEOF : _)    -> (reverse acc, ts1)
       []                     -> (reverse acc, ts1)
       (Token loc TkLet : r) ->
         let (ds, r1) = parseDeclBlock r
         in case r1 of
              (Token _ TkIn : r2) ->
                let (body, r3) = parseExpr r2
                in parseStmts (expectSemiOrEnd r3) (SExpr loc (ELet loc ds body) : acc)
              _ ->
                parseStmts (expectSemiOrEnd r1) (SLet loc ds : acc)
       _ ->
         let loc = peekLoc ts1
         in if isBindStmt ts1
            then let (p, ts2) = parsePat ts1
                     ts3 = case ts2 of
                             (Token _ TkLArrow : r) -> r
                             _                      -> parseErr ts2 "expected '<-' in do binding"
                     (e, ts4) = parseExpr ts3
                 in parseStmts (expectSemiOrEnd ts4) (SBind loc p e : acc)
            else let (e, ts2) = parseExpr ts1
                 in parseStmts (expectSemiOrEnd ts2) (SExpr loc e : acc)

parseAppExpr :: [Token] -> (Expr, [Token])
parseAppExpr ts =
  let (e0, ts1) = parseAExpr ts
  in parseAppRest e0 ts1

parseAppRest :: Expr -> [Token] -> (Expr, [Token])
parseAppRest acc (Token loc TkAt : r) =
  let (ty, r1) = parseTypeAtom r
  in parseAppRest (ETypeApp loc acc ty) r1
parseAppRest acc ts =
  if canStartAExpr ts
  then let loc = peekLoc ts
           (arg, ts1) = parseAExpr ts
       in parseAppRest (EApp loc acc arg) ts1
  else (acc, ts)

parseRecExprFields :: [Token] -> [(SLoc, QName, Expr)] -> ([(SLoc, QName, Expr)], Bool, [Token])
parseRecExprFields (Token _ TkRBrace : r) acc = (reverse acc, False, r)
parseRecExprFields (Token _ TkDotDot : Token _ TkRBrace : r) acc = (reverse acc, True, r)
parseRecExprFields (Token _ TkDotDot : Token _ TkComma : Token _ TkRBrace : r) acc = (reverse acc, True, r)
parseRecExprFields ts acc =
  let (floc, qf, ts1) = parseRecFieldName ts
      (e, ts3) =
        case ts1 of
          (Token _ TkEq : r) -> parseExpr r
          (Token _ TkComma : _) -> (EVar floc (QName Nothing (qnameBase qf)), ts1)
          (Token _ TkRBrace : _) -> (EVar floc (QName Nothing (qnameBase qf)), ts1)
          _ -> parseErr ts1 "expected '=', ',', or '}' in record binding"
      acc1 = (floc, qf, e) : acc
  in case ts3 of
       (Token _ TkComma : Token _ TkRBrace : r) -> (reverse acc1, False, r)
       (Token _ TkComma : r)                    -> parseRecExprFields r acc1
       (Token _ TkRBrace : r)                   -> (reverse acc1, False, r)
       _ -> parseErr ts3 "expected ',' or '}' in record binding"

parseRecSuffix :: Expr -> [Token] -> (Expr, [Token])
parseRecSuffix e0 (Token l TkLBrace : r) =
  let (binds, wc, r1) = parseRecExprFields r []
  in case e0 of
       ECon cloc q -> parseRecSuffix (ERecCon cloc q binds wc) r1
       _ ->
         if wc then dieLoc l "record wildcard (..) is not allowed in record update"
         else if null binds then dieLoc l "empty record update is not allowed"
         else parseRecSuffix (ERecUpd l e0 binds) r1
parseRecSuffix e0 ts = (e0, ts)

parseAExpr :: [Token] -> (Expr, [Token])
parseAExpr ts =
  let (e0, r) = parseAExprBase ts
  in parseRecSuffix e0 r

parseAExprBase :: [Token] -> (Expr, [Token])
parseAExprBase (Token loc (TkVar v) : r)       = (EVar loc (QName Nothing v), r)
parseAExprBase (Token loc (TkQVar m v) : r)    = (EVar loc (QName (Just m) v), r)
parseAExprBase (Token loc (TkCon c) : r)       = (ECon loc (QName Nothing c), r)
parseAExprBase (Token loc (TkQCon m c) : r)    = (ECon loc (QName (Just m) c), r)
parseAExprBase (Token loc (TkInt n) : r)       = (EInt loc n, r)
parseAExprBase (Token loc (TkBigInt s) : r)    = (EBigInt loc s, r)
parseAExprBase (Token loc (TkFloat s) : r)     = (EFloat loc s, r)
parseAExprBase (Token loc (TkChar n) : r)      = (EChar loc n, r)
parseAExprBase (Token loc (TkStr s) : r)       = (EStr loc s, r)
parseAExprBase (Token loc TkPrimitive : Token _ (TkStr p) : r) = (EPrim loc p, r)
parseAExprBase (Token loc TkPrimitive : ts)    = parseErr ts "expected string literal after '_primitive'"
parseAExprBase (Token loc TkLParen : r)        = parseParenExpr loc r
parseAExprBase (Token loc TkLBrack : r)        = parseBracketExpr loc r
parseAExprBase ts                              = parseErr ts "expected expression"

isOpSymName :: QName -> Bool
isOpSymName (QName _ s) = not (isConName s)

isMinusTok :: [Token] -> Bool
isMinusTok (Token _ (TkSym s) : _) = strEq s "-"
isMinusTok _                       = False

parseTupleSlots :: [Token] -> [Maybe Expr] -> ([Maybe Expr], [Token])
parseTupleSlots (Token _ TkRParen : r) acc = (reverse (Nothing : acc), r)
parseTupleSlots (Token _ TkComma : r) acc = parseTupleSlots r (Nothing : acc)
parseTupleSlots ts acc =
  let (e, ts1) = parseExpr ts
      acc1 = Just e : acc
  in case ts1 of
       (Token _ TkComma : r)  -> parseTupleSlots r acc1
       (Token _ TkRParen : r) -> (reverse acc1, r)
       _                      -> parseErr ts1 "expected ',' or ')' in tuple"

buildTupleOrSection :: SLoc -> [Maybe Expr] -> Expr
buildTupleOrSection loc slots =
  let isJustSlot (Just _) = True
      isJustSlot Nothing  = False
      allEmpty   = all (\s -> not (isJustSlot s)) slots
      allPresent = all isJustSlot slots
  in if allEmpty then
       ECon loc (QName Nothing (tupleConName (length slots)))
     else if allPresent then
       ETuple loc (map (\s -> case s of { Just e -> e; Nothing -> die "unreachable" }) slots)
     else
       let build [] _ pats es = (reverse pats, reverse es)
           build (Just e : rs) k pats es = build rs k pats (e : es)
           build (Nothing : rs) k pats es =
             let v = strAppend "$ts_" (showInt k)
             in build rs (k + 1) (PVar loc v : pats) (EVar loc (QName Nothing v) : es)
           (pats, es) = build slots 0 [] []
       in ELam loc pats (ETuple loc es)

parseParenExpr :: SLoc -> [Token] -> (Expr, [Token])
parseParenExpr loc (Token _ TkRParen : r) = (ETuple loc [], r)
parseParenExpr loc (Token _ TkComma : r) =
  let (slots, r1) = parseTupleSlots r [Nothing]
  in (buildTupleOrSection loc slots, r1)
parseParenExpr loc r =
  case tryParseInfixOp r of
    Just (oloc, qop, Token _ TkRParen : rEnd) ->
      -- Parenthesized operator: (+), (:), (`f`)
      if isOpSymName qop then (EVar oloc qop, rEnd) else (ECon oloc qop, rEnd)
    Just (_, qop, rArg) ->
      if isMinusTok r
      then
        -- (- e) is unary negation, NOT a right section!
        parseParenInner loc r
      else
        -- Right section (+ e), (: xs), (`quot` 2)
        let (e, r1) = parseInfixExpr rArg
        in (ESectR loc qop e, expectRParen r1)
    Nothing ->
      parseParenInner loc r

parseParenInner :: SLoc -> [Token] -> (Expr, [Token])
parseParenInner loc r =
  let (e1, r1) = parseExpr r
  in case r1 of
       (Token _ TkRParen : r2) -> (EParen loc e1, r2)
       (Token _ TkComma : r2) ->
         let (slots, r3) = parseTupleSlots r2 [Just e1]
         in (buildTupleOrSection loc slots, r3)
       _ ->
         case tryParseInfixOp r1 of
           Just (_, qop, Token _ TkRParen : r2) -> (ESectL loc e1 qop, r2)
           _ -> parseErr r1 "expected ')', ',', or operator in parenthesized expression"

parseExprList :: [Token] -> [Expr] -> ([Expr], [Token])
parseExprList ts acc =
  let (e, ts1) = parseExpr ts
      acc1 = e : acc
  in case ts1 of
       (Token _ TkComma : r) -> parseExprList r acc1
       _                     -> (reverse acc1, ts1)

-- At the start of a list item, Red.. is a constructor and range delimiter.
-- In operator position the same spelling can be a qualified (.) operator.
parseRangeStart :: [Token] -> (Expr, [Token])
parseRangeStart ts@(Token loc (TkQSym name op) : r) =
  if strEq op "." then (ECon loc (splitCanonQName name), Token loc TkDotDot : r)
  else parseExpr ts
parseRangeStart ts = parseExpr ts

parseQualStmts :: [Token] -> [Stmt] -> ([Stmt], [Token])
parseQualStmts ts acc =
  let (st, ts1) = parseQualStmt ts
      acc1 = st : acc
  in case ts1 of
       (Token _ TkComma : r) -> parseQualStmts r acc1
       _                     -> (reverse acc1, ts1)

parseBracketExpr :: SLoc -> [Token] -> (Expr, [Token])
parseBracketExpr loc (Token _ TkRBrack : r) = (EList loc [], r)
parseBracketExpr loc r =
  let (e1, r1) = parseRangeStart r
  in case r1 of
       (Token _ TkRBrack : r2) -> (EList loc [e1], r2)
       (Token _ TkPipe : r2) ->
         let (quals, r3) = parseQualStmts r2 []
         in (EListComp loc e1 quals, expectRBrack r3)
       (Token _ TkDotDot : Token l TkRBrack : _) ->
         dieLoc l "infinite list ranges are not supported"
       (Token _ TkDotDot : r2) ->
         let (e2, r3) = parseExpr r2
         in (EEnumFromTo loc e1 e2, expectRBrack r3)
       (Token _ TkComma : r2) ->
         let (e2, r3) = parseRangeStart r2
         in case r3 of
              (Token _ TkDotDot : Token l TkRBrack : _) ->
                dieLoc l "infinite list ranges are not supported"
              (Token _ TkDotDot : r4) ->
                let (e3, r5) = parseExpr r4
                in (EEnumFromThenTo loc e1 e2 e3, expectRBrack r5)
              (Token _ TkRBrack : r4) -> (EList loc [e1, e2], r4)
              (Token _ TkComma : r4) ->
                let (es, r5) = parseExprList r4 [e2, e1]
                in (EList loc es, expectRBrack r5)
              _ -> parseErr r3 "expected ',', '..', or ']' in list literal"
       _ -> parseErr r1 "expected ',', '..', or ']' in list literal"
