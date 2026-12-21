module Lsp.Server
  ( ServerState(..)
  , HandleResult(..)
  , emptyState
  , uriToPath
  , pathToUri
  , normalizeUri
  , addWorkspaceFile
  , addLibFile
  , setRootAndLib
  , handleMessagePure
  , encodeJsonStr
  , publishDiagsNotification
  ) where

import qualified Data.Aeson as J
import qualified Data.Map as M
import Fhs.Util (strStartsWith, strEndsWith, strTake, strDrop, strJoin, strIndexOf, strLastIndexOf, pathJoin)
import Fhs.Version (fastHsVersion)
import Fmt.Format (defaultConfig, formatSource)
import Lsp.Index
import qualified Network.URI as U

-- =========================================================================
-- Server State & Result Types
-- =========================================================================

-- ServerState rootDir libDir wsFiles openTexts libFiles isShutdown
data ServerState = ServerState Str Str (M.Map Str FileIndex) (M.Map Str Str) (M.Map Str FileIndex) Bool

emptyState :: Str -> Str -> ServerState
emptyState rootDir libDir = ServerState rootDir libDir M.empty M.empty M.empty False

addWorkspaceFile :: Str -> Str -> Str -> ServerState -> ServerState
addWorkspaceFile uri path text (ServerState r l ws op lb sh) =
  let nUri = normalizeUri uri
      fi = indexFile nUri path text
  in ServerState r l (M.insert nUri fi ws) op lb sh

addLibFile :: Str -> Str -> Str -> ServerState -> ServerState
addLibFile uri path text (ServerState r l ws op lb sh) =
  let nUri = normalizeUri uri
      fi = indexFile nUri path text
  in ServerState r l ws op (M.insert nUri fi lb) sh

setRootAndLib :: Str -> Str -> ServerState -> ServerState
setRootAndLib rootDir libDir (ServerState _ _ ws op lb sh) =
  ServerState rootDir libDir ws op lb sh

-- Actions returned to the IO loop so read-only queries run in ephemeral regions
-- while state mutations update the outer ServerState cleanly.
data HandleResult
  = HRReply [Str]  -- Read-only: send outgoing JSON messages, state unchanged
  | HRUpdate ServerState [Str]  -- Mutating: update ServerState and send outgoing messages
  | HRInit Str Str [Str]  -- Initialize requested: (newRootDir, newLibDir, outgoing replies)
  | HRReloadPaths [Str] ServerState  -- Reload specific file paths from disk (didClose / watched files)
  | HRExit Int  -- Exit server with given exit code

-- =========================================================================
-- URI <-> File Path Conversion (POSIX & Windows, UTF-8 / percent-encoding)
-- =========================================================================

normalizeSlashes :: Str -> Str
normalizeSlashes s =
  let replaced =
        if strIndexOf '\\' s < 0 then s
        else strFromChars (map (\c -> if c == '\\' then '/' else c) (strToChars s))
      trimEnd t =
        let n = strLen t
        in if n > 1 && strAt t (n - 1) == '/' && not (n == 3 && strAt t 1 == ':')
           then trimEnd (strTake (n - 1) t)
           else t
  in trimEnd replaced

uriToPath :: Str -> Str
uriToPath uri =
  let stripped =
        if strStartsWith "file://localhost/" uri then strDrop 16 uri
        else if strStartsWith "file://" uri then strDrop 7 uri
        else uri
      decoded =
        case U.urlDecode (strToChars stripped) of
          Right d -> strFromChars d
          Left _ -> stripped
      -- Handle Windows URI "/C:/path" -> "C:/path"
      winFix =
        if strLen decoded >= 3 && strAt decoded 0 == '/' && isAlphaNum (strAt decoded 1) && strAt decoded 2 == ':'
        then strDrop 1 decoded
        else decoded
  in normalizeSlashes winFix

encodeUriPathChars :: String -> String
encodeUriPathChars [] = []
encodeUriPathChars (c : cs) =
  let isSafe = isAlphaNum c || c == '/' || c == '-' || c == '_' || c == '.' || c == '~' || c == ':'
  in if isSafe then c : encodeUriPathChars cs
     else U.urlEncode [c] ++ encodeUriPathChars cs

pathToUri :: Str -> Str
pathToUri rawPath =
  let p = normalizeSlashes rawPath
      pWithSlash =
        if strNull p then "/"
        else if strAt p 0 == '/' then p
        else strAppend "/" p
      encoded = strFromChars (encodeUriPathChars (strToChars pWithSlash))
  in strAppend "file://" encoded

normalizeUri :: Str -> Str
normalizeUri uri =
  if strStartsWith "file://" uri then pathToUri (uriToPath uri) else uri

-- =========================================================================
-- JSON Encoding & Extraction Helpers (using built-in Data.Aeson)
-- =========================================================================

encodeJsonStr :: J.Value -> Str
encodeJsonStr v = strFromChars (J.encode v)

jObjLookup :: String -> J.Object -> Maybe J.Value
jObjLookup = M.lookup

jField :: String -> J.Value -> Maybe J.Value
jField k (J.Object m) = M.lookup k m
jField _ _ = Nothing

jStr :: J.Value -> Maybe Str
jStr (J.String s) = Just (strFromChars s)
jStr _ = Nothing

jInt :: J.Value -> Maybe Int
jInt (J.Number d) = Just (truncate d)
jInt _ = Nothing

jBool :: J.Value -> Maybe Bool
jBool (J.Bool b) = Just b
jBool _ = Nothing

jArr :: J.Value -> Maybe [J.Value]
jArr (J.Array xs) = Just xs
jArr _ = Nothing

jPos :: LspPos -> J.Value
jPos (LspPos l c) = J.object ["line" J..= l, "character" J..= c]

jRange :: LspRange -> J.Value
jRange (LspRange s e) = J.object ["start" J..= jPos s, "end" J..= jPos e]

jLocation :: Str -> LspRange -> J.Value
jLocation uri rng = J.object ["uri" J..= uri, "range" J..= jRange rng]

jDiag :: LspDiag -> J.Value
jDiag (LspDiag rng sev msg) =
  J.object
    [ "range" J..= jRange rng
    , "severity" J..= sev
    , "source" J..= ("fhsls" :: Str)
    , "message" J..= msg
    ]

jDocSym :: SymInfo -> J.Value
jDocSym (SymInfo nm det _ kind rng sel ch) =
  let base =
        [ "name" J..= nm
        , "kind" J..= kind
        , "range" J..= jRange rng
        , "selectionRange" J..= jRange sel
        ]
      withDet = if strNull det then base else ("detail" J..= det) : base
      withCh = if null ch then withDet else ("children" J..= map jDocSym ch) : withDet
  in J.object withCh

jSymInfo :: Str -> Str -> SymInfo -> J.Value
jSymInfo uri container (SymInfo nm _ _ kind rng _ _) =
  J.object
    [ "name" J..= nm
    , "kind" J..= kind
    , "containerName" J..= container
    , "location" J..= jLocation uri rng
    ]

rpcResult :: J.Value -> J.Value -> Str
rpcResult reqId res =
  encodeJsonStr (J.object ["jsonrpc" J..= ("2.0" :: Str), "id" J..= reqId, "result" J..= res])

rpcError :: J.Value -> Int -> Str -> Str
rpcError reqId code msg =
  encodeJsonStr
    (J.object
      [ "jsonrpc" J..= ("2.0" :: Str)
      , "id" J..= reqId
      , "error" J..= J.object ["code" J..= code, "message" J..= msg]
      ])

rpcNotif :: Str -> J.Value -> Str
rpcNotif method params =
  encodeJsonStr (J.object ["jsonrpc" J..= ("2.0" :: Str), "method" J..= method, "params" J..= params])

publishDiagsNotification :: FileIndex -> Str
publishDiagsNotification (FileIndex uri _ _ _ _ _ _ _ _ _ diags) =
  rpcNotif "textDocument/publishDiagnostics"
    (J.object ["uri" J..= uri, "diagnostics" J..= map jDiag diags])

parsePosParam :: J.Value -> Maybe LspPos
parsePosParam v =
  case (jField "line" v >>= jInt, jField "character" v >>= jInt) of
    (Just l, Just c) -> Just (LspPos l c)
    _ -> Nothing

parseRangeParam :: J.Value -> Maybe LspRange
parseRangeParam v =
  case (jField "start" v >>= parsePosParam, jField "end" v >>= parsePosParam) of
    (Just s, Just e) -> Just (LspRange s e)
    _ -> Nothing

parseTextDocUri :: J.Value -> Maybe Str
parseTextDocUri params =
  case jField "textDocument" params >>= jField "uri" >>= jStr of
    Just u -> Just (normalizeUri u)
    Nothing -> Nothing

-- =========================================================================
-- Symbol Resolution Engine (Go-to-Def, Hover, References, Rename, Completion)
-- =========================================================================

-- ResolvedSym targetUri targetModName symInfo isLocal mLocalScopeRange
data ResolvedSym = ResolvedSym Str Str SymInfo Bool (Maybe LspRange)

lookupFileByUri :: ServerState -> Str -> Maybe FileIndex
lookupFileByUri (ServerState _ _ ws _ lb _) uri =
  let nUri = normalizeUri uri
  in case M.lookup nUri ws of
    Just fi -> Just fi
    Nothing -> M.lookup nUri lb

allSearchFiles :: ServerState -> [FileIndex]
allSearchFiles (ServerState _ _ ws _ lb _) = M.elems ws ++ M.elems lb

findFilesByModule :: ServerState -> Str -> [FileIndex]
findFilesByModule st modName =
  filter (\(FileIndex _ _ m _ _ _ _ _ _ _ _) -> strEq m modName) (allSearchFiles st)

-- Does an ImpEntry admit unqualified symbol `nm`?
importAdmitsUnqual :: ImpEntry -> Str -> Bool
importAdmitsUnqual (ImpEntry _ isQual _ isHid mItems _) nm =
  if isQual then False
  else
    case mItems of
      Nothing -> True
      Just items ->
        let inList = any (strEq nm) items
        in if isHid then not inList else inList

-- Find symbol named `nm` in a FileIndex (top-level + constructors + fields + methods).
findSymInFile :: FileIndex -> Str -> Maybe SymInfo
findSymInFile (FileIndex _ _ modName _ _ _ _ _ syms _ _) nm =
  let flat = flattenSymbols modName syms
      -- Prefer top-level declaration over nested method/field when names match (e.g. Rec type vs Rec con)
      findTop [] = Nothing
      findTop (s@(SymInfo sNm _ _ _ _ _ _) : rest) =
        if strEq sNm nm then Just s else findTop rest
      findFlat [] = Nothing
      findFlat ((_, s@(SymInfo sNm _ _ _ _ _ _)) : rest) =
        if strEq sNm nm then Just s else findFlat rest
  in case findTop syms of
    Just s -> Just s
    Nothing -> findFlat flat

findSymInModules :: ServerState -> [Str] -> Str -> Maybe ResolvedSym
findSymInModules _ [] _ = Nothing
findSymInModules st (mName : ms) nm =
  let fs = findFilesByModule st mName
      tryFiles [] = findSymInModules st ms nm
      tryFiles (fi@(FileIndex u _ m _ _ _ _ _ _ _ _) : rest) =
        case findSymInFile fi nm of
          Just s -> Just (ResolvedSym u m s False Nothing)
          Nothing -> tryFiles rest
  in tryFiles fs

-- Check if cursor is on a module name in an `import` line.
findImportModAtPos :: FileIndex -> LspPos -> Maybe ImpEntry
findImportModAtPos (FileIndex _ _ _ _ _ _ _ imps _ _ _) pos =
  let go [] = Nothing
      go (ie@(ImpEntry _ _ _ _ _ rng) : rest) =
        if rangeContainsPos rng pos then Just ie else go rest
  in go imps

-- Resolve token at cursor to its defining symbol.
resolveAtPos :: ServerState -> FileIndex -> LspPos -> Maybe (SpanTok, ResolvedSym)
resolveAtPos st fi@(FileIndex curUri _ curMod _ _ _ _ imps _ _ _) pos =
  case tokenAtPos fi pos of
    Nothing -> Nothing
    Just tok ->
      let q = stQual tok
          b = stBase tok
          k = stKind tok
      in if isSTKind k STLit || isSTKind k STOpen || isSTKind k STClose ||
        isSTKind k STComma || isSTKind k STSemi
         then Nothing
         else if isSTKind k STVar && isKeywordStr b then Nothing
         else if not (strNull q) then
           -- Qualified lookup: resolve alias via current file's imports
           let aliasMods = [m | ImpEntry m _ al _ _ _ <- imps, strEq al q || strEq m q]
               searchMods = if null aliasMods then [q] else aliasMods
           in case findSymInModules st searchMods b of
             Just r -> Just (tok, r)
             Nothing -> Nothing
         else
           -- 1. Check local `where` children in enclosing function
           let localHit =
                 case findEnclosingFunc fi pos of
                   Just (SymInfo _ _ _ _ encRng _ ch) ->
                     let goCh [] = Nothing
                         goCh (c@(SymInfo cNm _ _ _ _ _ _) : cs) =
                           if strEq cNm b then Just (ResolvedSym curUri curMod c True (Just encRng))
                           else goCh cs
                     in goCh ch
                   Nothing -> Nothing
           in case localHit of
             Just r -> Just (tok, r)
             Nothing ->
               -- 2. Check same-file definitions
               case findSymInFile fi b of
                 Just s -> Just (tok, ResolvedSym curUri curMod s False Nothing)
                 Nothing ->
                   -- 3. Check unqualified imports
                   let impMods = [m | ie@(ImpEntry m _ _ _ _ _) <- imps, importAdmitsUnqual ie b]
                       preludeMods = ["FastPrelude", "Prelude"]
                   in case findSymInModules st (impMods ++ preludeMods) b of
                     Just r -> Just (tok, r)
                     Nothing ->
                       -- 4. Workspace-wide fallback
                       let ServerState _ _ ws _ _ _ = st
                           tryWs [] = Nothing
                           tryWs (wfi@(FileIndex wu _ wm _ _ _ _ _ _ _ _) : wsRest) =
                             case findSymInFile wfi b of
                               Just s -> Just (ResolvedSym wu wm s False Nothing)
                               Nothing -> tryWs wsRest
                       in case tryWs (M.elems ws) of
                         Just r -> Just (tok, r)
                         Nothing -> Nothing

isKeywordStr :: Str -> Bool
isKeywordStr s =
  strEq s "case" || strEq s "class" || strEq s "data" || strEq s "default" ||
  strEq s "deriving" || strEq s "do" || strEq s "else" || strEq s "foreign" ||
  strEq s "if" || strEq s "import" || strEq s "in" || strEq s "infix" ||
  strEq s "infixl" || strEq s "infixr" || strEq s "instance" || strEq s "let" ||
  strEq s "module" || strEq s "newtype" || strEq s "of" || strEq s "then" ||
  strEq s "type" || strEq s "where" || strEq s "_primitive"

-- =========================================================================
-- Individual LSP Method Handlers
-- =========================================================================

-- 1. initialize
handleInitialize :: ServerState -> J.Value -> J.Value -> HandleResult
handleInitialize (ServerState curRoot curLib _ _ _ _) reqId params =
  let rootFromFolders =
        case jField "workspaceFolders" params >>= jArr of
          Just (f0 : _) -> jField "uri" f0 >>= jStr
          _ -> Nothing
      rootFromUri = jField "rootUri" params >>= jStr
      rootFromPath = jField "rootPath" params >>= jStr
      newRoot =
        case rootFromUri of
          Just u | not (strNull u) -> uriToPath u
          _ -> case rootFromFolders of
            Just u | not (strNull u) -> uriToPath u
            _ -> case rootFromPath of
              Just p | not (strNull p) -> normalizeSlashes p
              _ -> curRoot
      caps =
        J.object
          ["textDocumentSync" J..=
            J.object
              [ "openClose" J..= True
              , "change" J..= (1 :: Int)
              , "save" J..= J.object ["includeText" J..= True]
              ]
          , "documentSymbolProvider" J..= True
          , "workspaceSymbolProvider" J..= True
          , "definitionProvider" J..= True
          , "referencesProvider" J..= True
          , "hoverProvider" J..= True
          , "completionProvider" J..= J.object ["triggerCharacters" J..= ([".", ":"] :: [Str])]
          , "documentFormattingProvider" J..= True
          , "renameProvider" J..= J.object ["prepareProvider" J..= True]
          ]
      res =
        J.object
          [ "capabilities" J..= caps
          , "serverInfo" J..= J.object ["name" J..= ("fhsls" :: Str), "version" J..= fastHsVersion]
          ]
  in HRInit newRoot curLib [rpcResult reqId res]

-- 2. textDocument/documentSymbol
handleDocumentSymbol :: ServerState -> J.Value -> J.Value -> HandleResult
handleDocumentSymbol st reqId params =
  case parseTextDocUri params >>= lookupFileByUri st of
    Nothing -> HRReply [rpcResult reqId (J.Array [])]
    Just (FileIndex _ _ _ _ _ _ _ _ syms _ _) ->
      HRReply [rpcResult reqId (J.Array (map jDocSym syms))]

-- 3. workspace/symbol (case-insensitive substring/prefix match across workspace!)
toLowerStr :: Str -> Str
toLowerStr s =
  let n = strLen s
      go i acc =
        if i >= n then strFromChars (reverse acc)
        else
          let c = strAt s i
              c1 = if c >= 'A' && c <= 'Z' then chr (ord c + 32) else c
          in go (i + 1) (c1 : acc)
  in go 0 []

strContainsCi :: Str -> Str -> Bool
strContainsCi needleLow hayLow =
  let ln = strLen needleLow
      lh = strLen hayLow
      go i =
        if i + ln > lh then False
        else if strEq needleLow (strSlice hayLow i ln) then True
        else go (i + 1)
  in if ln == 0 then True else go 0

matchScore :: Str -> Str -> Int
-- 0 = exact, 1 = prefix, 2 = substring, 3 = no match
matchScore qLow name =
  if strNull qLow then 1
  else
    let nLow = toLowerStr name
    in if strEq qLow nLow then 0
       else if strStartsWith qLow nLow then 1
       else if strContainsCi qLow nLow then 2
       else 3

handleWorkspaceSymbol :: ServerState -> J.Value -> J.Value -> HandleResult
handleWorkspaceSymbol (ServerState _ _ ws _ _ _) reqId params =
  let q = case jField "query" params >>= jStr of { Just s -> s; Nothing -> "" }
      qLow = toLowerStr q
      collectFile (FileIndex uri _ modName _ _ _ _ _ syms _ _) =
        let flat = flattenSymbols modName syms
            keep [] acc = reverse acc
            keep ((cont, s@(SymInfo nm _ _ _ _ _ _)) : rest) acc =
              let sc = matchScore qLow nm
              in if sc < 3 then keep rest ((sc, jSymInfo uri cont s) : acc)
                 else keep rest acc
        in keep flat []
      allHits = concatMap collectFile (M.elems ws)
      exact = [v | (0, v) <- allHits]
      pfx = [v | (1, v) <- allHits]
      sub = [v | (2, v) <- allHits]
      ordered = take 500 (exact ++ pfx ++ sub)
  in HRReply [rpcResult reqId (J.Array ordered)]

-- 4. textDocument/definition
handleDefinition :: ServerState -> J.Value -> J.Value -> HandleResult
handleDefinition st reqId params =
  case (parseTextDocUri params >>= lookupFileByUri st, jField "position" params >>= parsePosParam) of
    (Just fi, Just pos) ->
      -- First check if cursor is on an import module name (`import Data.Map`)
      case findImportModAtPos fi pos of
        Just (ImpEntry modName _ _ _ _ _) ->
          case findFilesByModule st modName of
            (FileIndex targetUri _ _ _ _ _ _ _ _ _ _ : _) ->
              let loc = jLocation targetUri (LspRange (LspPos 0 0) (LspPos 0 0))
              in HRReply [rpcResult reqId (J.Array [loc])]
            [] -> HRReply [rpcResult reqId J.Null]
        Nothing ->
          case resolveAtPos st fi pos of
            Just (_, ResolvedSym targetUri _ (SymInfo _ _ _ _ _ selRng _) _ _) ->
              HRReply [rpcResult reqId (J.Array [jLocation targetUri selRng])]
            Nothing -> HRReply [rpcResult reqId J.Null]
    _ -> HRReply [rpcResult reqId J.Null]

-- 5. textDocument/hover
kindLabel :: Int -> Str
kindLabel k
  | k == skStruct = "type"
  | k == skConstructor = "constructor"
  | k == skField = "record field"
  | k == skClass = "type / instance"
  | k == skInterface = "type class"
  | k == skMethod = "method"
  | k == skFunction = "value"
  | otherwise = "symbol"

formatHoverMarkdown :: Str -> SymInfo -> Str
formatHoverMarkdown modName (SymInfo nm det doc kind _ _ _) =
  let headerLine =
        if strNull det then strConcat [nm, "  -- ", kindLabel kind]
        else if kind == skFunction || kind == skMethod || kind == skField then
          strConcat [nm, " :: ", det]
        else det
      codeBlock = strConcat ["```haskell\n", headerLine, "\n```"]
      modLine = strConcat ["*Defined in `", modName, "`*"]
      docPart = if strNull doc then "" else strConcat ["\n\n---\n\n", doc]
  in strConcat [codeBlock, "\n\n", modLine, docPart]

handleHover :: ServerState -> J.Value -> J.Value -> HandleResult
handleHover st reqId params =
  case (parseTextDocUri params >>= lookupFileByUri st, jField "position" params >>= parsePosParam) of
    (Just fi, Just pos) ->
      case findImportModAtPos fi pos of
        Just (ImpEntry modName _ _ _ _ modRng) ->
          case findFilesByModule st modName of
            (FileIndex _ path _ _ _ _ _ _ syms _ _ : _) ->
              let md = strConcat
                    [ "```haskell\nmodule ", modName, "\n```\n\n"
                    , "*File:* `", path, "`  \n"
                    , "*Top-level declarations:* ", showInt (length syms)
                    ]
                  res = J.object
                    [ "contents" J..= J.object ["kind" J..= ("markdown" :: Str), "value" J..= md]
                    , "range" J..= jRange modRng
                    ]
              in HRReply [rpcResult reqId res]
            [] -> HRReply [rpcResult reqId J.Null]
        Nothing ->
          case resolveAtPos st fi pos of
            Just (tok, ResolvedSym _ modName sym _ _) ->
              let md = formatHoverMarkdown modName sym
                  res = J.object
                    [ "contents" J..= J.object ["kind" J..= ("markdown" :: Str), "value" J..= md]
                    , "range" J..= jRange (stRange tok)
                    ]
              in HRReply [rpcResult reqId res]
            Nothing -> HRReply [rpcResult reqId J.Null]
    _ -> HRReply [rpcResult reqId J.Null]

-- 6. textDocument/references (scope-aware, token-accurate across workspace!)
eqRange :: LspRange -> LspRange -> Bool
eqRange (LspRange (LspPos l1 c1) (LspPos l2 c2)) (LspRange (LspPos l3 c3) (LspPos l4 c4)) =
  l1 == l3 && c1 == c3 && l2 == l4 && c2 == c4

-- Check whether a token position in `fi` is shadowed by a local `where` binding of `nm`
-- belonging to a DIFFERENT scope.
isShadowedLocally :: FileIndex -> Str -> LspPos -> Bool
isShadowedLocally fi nm pos =
  case findEnclosingFunc fi pos of
    Just (SymInfo _ _ _ _ _ _ ch) ->
      any (\(SymInfo cNm _ _ _ _ _ _) -> strEq cNm nm) ch
    Nothing -> False

-- Collect [(uri, baseEditRange)] of all references to symbol at `pos`.
collectReferences :: ServerState -> FileIndex -> LspPos -> Bool -> [(Str, LspRange)]
collectReferences st@(ServerState _ _ ws _ _ _) fi@(FileIndex curUri _ _ _ _ _ _ _ _ _ _) pos includeDecl =
  case tokenAtPos fi pos of
    Nothing -> []
    Just tok ->
      let k = stKind tok
          rawBase = stBase tok
      in if isSTKind k STLit || isSTKind k STOpen || isSTKind k STClose ||
        isSTKind k STComma || isSTKind k STSemi || (isSTKind k STVar && isKeywordStr rawBase)
         then []
         else
           case resolveAtPos st fi pos of
             Just (_, ResolvedSym defUri defMod (SymInfo symNm _ _ _ _ defSel _) True (Just localRng)) ->
               -- Strictly local `where` symbol: search only within enclosing function in curUri!
               let FileIndex _ _ _ _ _ _ _ _ _ toks _ = fi
                   hits =
                     [(curUri, stBaseRange t)
                     | t <- toks
                     , strNull (stQual t)
                     , strEq (stBase t) symNm
                     , rangeContainsPos localRng (LspPos (stLine t) (stStart t))
                     , includeDecl || not (eqRange (stBaseRange t) defSel)
                     ]
               in hits
             mResolved ->
               let (symNm, mDefInfo) =
                     case mResolved of
                       Just (_, ResolvedSym du dm (SymInfo sn _ _ _ _ ds _) _ _) -> (sn, Just (du, dm, ds))
                       Nothing -> (rawBase, Nothing)
                   searchOne (wfi@(FileIndex wu _ wm _ _ _ _ wImps _ wToks _)) =
                     let (allowUnqual, allowedQuals, checkShadow) =
                           case mDefInfo of
                             Nothing -> (True, [], False)
                             Just (du, dm, _) ->
                               let sameM = strEq wu du || strEq wm dm
                                   unqImp = any (\ie@(ImpEntry m _ _ _ _ _) -> strEq m dm && importAdmitsUnqual ie symNm) wImps
                                   isPrel = strEq dm "FastPrelude" || strEq dm "Prelude"
                                   hidPrel = any (\ie@(ImpEntry m _ _ _ _ _) -> strEq m dm && not (importAdmitsUnqual ie symNm)) wImps
                                   als = [al | ImpEntry m _ al _ _ _ <- wImps, strEq m dm] ++
                                         [m | ImpEntry m _ _ _ _ _ <- wImps, strEq m dm]
                               in (sameM || unqImp || (isPrel && not hidPrel), als, not sameM || True)
                         isModNameTok t =
                           any (\(ImpEntry _ _ _ _ _ mr) -> eqRange (stRange t) mr) wImps
                         matchesTok t =
                           let tk = stKind t
                               tq = stQual t
                               tb = stBase t
                               tRng = stBaseRange t
                               tPos = LspPos (stLine t) (stStart t)
                               isDeclSelf =
                                 case mDefInfo of
                                   Just (du, _, ds) -> strEq wu du && eqRange tRng ds
                                   Nothing -> False
                           in if not (strEq tb symNm) then False
                              else if isSTKind tk STLit || isSTKind tk STOpen || isSTKind tk STClose ||
                                isSTKind tk STComma || isSTKind tk STSemi then False
                              else if isModNameTok t then False
                              else if not includeDecl && isDeclSelf then False
                              else if strNull tq then
                                allowUnqual && not (checkShadow && not isDeclSelf && isShadowedLocally wfi symNm tPos)
                              else any (strEq tq) allowedQuals
                     in [(wu, stBaseRange t) | t <- wToks, matchesTok t]
               in concatMap searchOne (M.elems ws)

handleReferences :: ServerState -> J.Value -> J.Value -> HandleResult
handleReferences st reqId params =
  case (parseTextDocUri params >>= lookupFileByUri st, jField "position" params >>= parsePosParam) of
    (Just fi, Just pos) ->
      let incDecl =
            case jField "context" params >>= jField "includeDeclaration" >>= jBool of
              Just b -> b
              Nothing -> True
          refs = collectReferences st fi pos incDecl
          locs = map (\(u, r) -> jLocation u r) refs
      in HRReply [rpcResult reqId (J.Array locs)]
    _ -> HRReply [rpcResult reqId (J.Array [])]

-- 7. textDocument/completion (imports, qualified M., local/file/imported/prelude + keywords)
completionKindForSym :: Int -> Int
completionKindForSym sk
  | sk == skModule = 9  -- Module
  | sk == skStruct = 22  -- Struct
  | sk == skClass = 7  -- Class
  | sk == skInterface = 8  -- Interface
  | sk == skConstructor = 4  -- Constructor
  | sk == skField = 5  -- Field
  | sk == skMethod = 2  -- Method
  | otherwise = 3  -- Function

jCompItem :: Str -> Int -> Str -> Str -> J.Value
jCompItem label kind det doc =
  let base = ["label" J..= label, "kind" J..= kind]
      d1 = if strNull det then base else ("detail" J..= det) : base
      d2 = if strNull doc then d1 else ("documentation" J..= doc) : d1
  in J.object d2

haskellKeywords :: [Str]
haskellKeywords =
  [ "module", "import", "qualified", "as", "hiding", "where", "data", "newtype"
  , "type", "class", "instance", "deriving", "do", "let", "in", "case", "of"
  , "if", "then", "else", "infix", "infixl", "infixr", "foreign", "default"
  , "withRegion", "otherwise", "True", "False", "Just", "Nothing", "Left", "Right"
  ]

isIdentPfxChar :: Char -> Bool
isIdentPfxChar c = isAlphaNum c || c == '_' || c == '\'' || c == '.'

extractTrailingPrefix :: Str -> Str
extractTrailingPrefix s =
  let n = strLen s
      go i = if i > 0 && isIdentPfxChar (strAt s (i - 1)) then go (i - 1) else i
      a = go n
  in strDrop a s

trimLeadSp :: Str -> Str
trimLeadSp s =
  let n = strLen s
      go i = if i < n && (strAt s i == ' ' || strAt s i == '\t') then go (i + 1) else i
  in strDrop (go 0) s

dedupCompItems :: [(Str, Int, Str, Str)] -> [(Str, Int, Str, Str)]
dedupCompItems xs =
  let go [] _ acc = reverse acc
      go (item@(lbl, _, _, _) : rest) seen acc =
        if M.member lbl seen then go rest seen acc
        else go rest (M.insert lbl () seen) (item : acc)
  in go xs M.empty []

handleCompletion :: ServerState -> J.Value -> J.Value -> HandleResult
handleCompletion st reqId params =
  case (parseTextDocUri params >>= lookupFileByUri st, jField "position" params >>= parsePosParam) of
    (Just fi@(FileIndex _ _ curMod _ _ _ _ imps curSyms _ _), Just pos) ->
      let linePfx = linePrefixAtPos fi pos
          trimmed = trimLeadSp linePfx
          tokPfx = extractTrailingPrefix linePfx
          isImpLine = strStartsWith "import " trimmed
          allModNames =
            let raw = [m | FileIndex _ _ m _ _ _ _ _ _ _ _ <- allSearchFiles st, not (strEq m "Main")]
                go [] seen acc = reverse acc
                go (m : ms) seen acc =
                  if M.member m seen then go ms seen acc else go ms (M.insert m () seen) (m : acc)
            in go raw M.empty []
          items =
            if isImpLine then
              -- Module name completion
              let pfx = if strEq tokPfx "qualified" || strEq tokPfx "import" then "" else tokPfx
                  pLow = toLowerStr pfx
              in [jCompItem m 9 "module" ""
                 | m <- allModNames
                 , strNull pLow || strStartsWith pLow (toLowerStr m)
                 ]
            else
              let dotPos = strLastIndexOf '.' tokPfx
              in if dotPos > 0 then
                -- Qualified completion: M.loo... -> symbols from module aliased as M
                let qual = strTake dotPos tokPfx
                    subPfx = toLowerStr (strDrop (dotPos + 1) tokPfx)
                    targetMods =
                      let als = [m | ImpEntry m _ al _ _ _ <- imps, strEq al qual || strEq m qual]
                      in if null als then [qual] else als
                    cands =
                      [(nm, completionKindForSym k, det, doc)
                      | mName <- targetMods
                      , FileIndex _ _ fm _ _ _ _ _ fSyms _ _ <- findFilesByModule st mName
                      , (_, SymInfo nm det doc k _ _ _) <- flattenSymbols fm fSyms
                      , strNull subPfx || strStartsWith subPfx (toLowerStr nm)
                      ]
                in map (\(l, k, d, dc) -> jCompItem l k d dc) (take 200 (dedupCompItems cands))
                 else
                   -- Unqualified completion: local where -> current file -> imports -> prelude -> keywords
                   let pLow = toLowerStr tokPfx
                       matches nm = strNull pLow || strStartsWith pLow (toLowerStr nm)
                       localCands =
                         case findEnclosingFunc fi pos of
                           Just (SymInfo _ _ _ _ _ _ ch) ->
                             [(nm, completionKindForSym k, det, doc) | SymInfo nm det doc k _ _ _ <- ch, matches nm]
                           Nothing -> []
                       fileCands =
                         [(nm, completionKindForSym k, det, doc)
                         | (_, SymInfo nm det doc k _ _ _) <- flattenSymbols curMod curSyms
                         , matches nm
                         ]
                       impCands =
                         [(nm, completionKindForSym k, det, doc)
                         | ie@(ImpEntry m isQ _ _ _ _) <- imps
                         , not isQ
                         , FileIndex _ _ fm _ _ _ _ _ fSyms _ _ <- findFilesByModule st m
                         , (_, SymInfo nm det doc k _ _ _) <- flattenSymbols fm fSyms
                         , matches nm && importAdmitsUnqual ie nm
                         ]
                       prelCands =
                         [(nm, completionKindForSym k, det, doc)
                         | pm <- ["FastPrelude", "Prelude"]
                         , FileIndex _ _ fm _ _ _ _ _ fSyms _ _ <- findFilesByModule st pm
                         , (_, SymInfo nm det doc k _ _ _) <- flattenSymbols fm fSyms
                         , matches nm
                         ]
                       kwCands = [(kw, 14, "keyword", "") | kw <- haskellKeywords, matches kw]
                       merged = take 200 (dedupCompItems (localCands ++ fileCands ++ impCands ++ prelCands ++ kwCands))
                   in map (\(l, k, d, dc) -> jCompItem l k d dc) merged
          res = J.object ["isIncomplete" J..= False, "items" J..= J.Array items]
      in HRReply [rpcResult reqId res]
    _ -> HRReply [rpcResult reqId (J.object ["isIncomplete" J..= False, "items" J..= J.Array []])]

-- 8. textDocument/formatting (powered directly by Fmt.Format!)
handleFormatting :: ServerState -> J.Value -> J.Value -> HandleResult
handleFormatting st reqId params =
  case parseTextDocUri params >>= lookupFileByUri st of
    Nothing -> HRReply [rpcResult reqId (J.Array [])]
    Just (FileIndex _ _ _ text lineCnt lineLens _ _ _ _ _) ->
      case formatSource defaultConfig text of
        Left _ -> HRReply [rpcResult reqId (J.Array [])]
        Right formatted ->
          if strEq text formatted then HRReply [rpcResult reqId (J.Array [])]
          else
            let endLine = max 0 (lineCnt - 1)
                endChar = if null lineLens then 0 else last lineLens
                fullRng = LspRange (LspPos 0 0) (LspPos endLine endChar)
                edit = J.object ["range" J..= jRange fullRng, "newText" J..= formatted]
            in HRReply [rpcResult reqId (J.Array [edit])]

-- 9. textDocument/prepareRename & textDocument/rename
handlePrepareRename :: ServerState -> J.Value -> J.Value -> HandleResult
handlePrepareRename st reqId params =
  case (parseTextDocUri params >>= lookupFileByUri st, jField "position" params >>= parsePosParam) of
    (Just fi, Just pos) ->
      case tokenAtPos fi pos of
        Just tok ->
          let k = stKind tok
              b = stBase tok
          in if isSTKind k STLit || isSTKind k STOpen || isSTKind k STClose ||
            isSTKind k STComma || isSTKind k STSemi || (isSTKind k STVar && isKeywordStr b)
             then HRReply [rpcResult reqId J.Null]
             else
               let res = J.object ["range" J..= jRange (stBaseRange tok), "placeholder" J..= b]
               in HRReply [rpcResult reqId res]
        Nothing -> HRReply [rpcResult reqId J.Null]
    _ -> HRReply [rpcResult reqId J.Null]

groupEditsByUri :: Str -> [(Str, LspRange)] -> M.Map String J.Value
groupEditsByUri newName refs =
  let insertOne m (u, rng) =
        let uk = strToChars u
            ed = J.object ["range" J..= jRange rng, "newText" J..= newName]
        in case M.lookup uk m of
          Just (J.Array xs) -> M.insert uk (J.Array (xs ++ [ed])) m
          _ -> M.insert uk (J.Array [ed]) m
  in foldl insertOne M.empty refs

handleRename :: ServerState -> J.Value -> J.Value -> HandleResult
handleRename st reqId params =
  case (parseTextDocUri params >>= lookupFileByUri st,
        jField "position" params >>= parsePosParam,
        jField "newName" params >>= jStr) of
    (Just fi, Just pos, Just newName) | not (strNull newName) ->
      let refs = collectReferences st fi pos True
      in if null refs then HRReply [rpcResult reqId J.Null]
         else
           let changesMap = groupEditsByUri newName refs
           in HRReply [rpcResult reqId (J.object ["changes" J..= J.Object changesMap])]
    _ -> HRReply [rpcResult reqId J.Null]

-- 10. Document Sync Notifications (didOpen / didChange / didSave / didClose)
handleDidOpen :: ServerState -> J.Value -> HandleResult
handleDidOpen (ServerState r l ws op lb sh) params =
  case (jField "textDocument" params >>= jField "uri" >>= jStr,
        jField "textDocument" params >>= jField "text" >>= jStr) of
    (Just rawUri, Just text) ->
      let uri = normalizeUri rawUri
          path = uriToPath uri
          fi = indexFile uri path text
          st1 = ServerState r l (M.insert uri fi ws) (M.insert uri text op) lb sh
      in HRUpdate st1 [publishDiagsNotification fi]
    _ -> HRReply []

applyChangesList :: Str -> [J.Value] -> Str
applyChangesList txt [] = txt
applyChangesList txt (chg : rest) =
  case jField "text" chg >>= jStr of
    Nothing -> applyChangesList txt rest
    Just newTxt ->
      case jField "range" chg >>= parseRangeParam of
        Nothing -> applyChangesList newTxt rest
        Just rng -> applyChangesList (applyIncrementalEdit txt rng newTxt) rest

handleDidChange :: ServerState -> J.Value -> HandleResult
handleDidChange st@(ServerState r l ws op lb sh) params =
  case (parseTextDocUri params, jField "contentChanges" params >>= jArr) of
    (Just uri, Just changes) ->
      let curTxt =
            case M.lookup uri op of
              Just t -> t
              Nothing ->
                case M.lookup uri ws of
                  Just (FileIndex _ _ _ t _ _ _ _ _ _ _) -> t
                  Nothing -> ""
          newTxt = applyChangesList curTxt changes
          path = uriToPath uri
          fi = indexFile uri path newTxt
          st1 = ServerState r l (M.insert uri fi ws) (M.insert uri newTxt op) lb sh
      in HRUpdate st1 [publishDiagsNotification fi]
    _ -> HRReply []

handleDidSave :: ServerState -> J.Value -> HandleResult
handleDidSave st@(ServerState r l ws op lb sh) params =
  case parseTextDocUri params of
    Nothing -> HRReply []
    Just uri ->
      case jField "text" params >>= jStr of
        Just text ->
          let path = uriToPath uri
              fi = indexFile uri path text
              st1 = ServerState r l (M.insert uri fi ws) (M.insert uri text op) lb sh
          in HRUpdate st1 [publishDiagsNotification fi]
        Nothing ->
          -- Reload from disk via IO loop
          HRReloadPaths [uriToPath uri] st

handleDidClose :: ServerState -> J.Value -> HandleResult
handleDidClose (ServerState r l ws op lb sh) params =
  case parseTextDocUri params of
    Nothing -> HRReply []
    Just uri ->
      let st1 = ServerState r l ws (M.delete uri op) lb sh
      in HRReloadPaths [uriToPath uri] st1

handleWatchedFiles :: ServerState -> J.Value -> HandleResult
handleWatchedFiles st params =
  case jField "changes" params >>= jArr of
    Just chgs ->
      let paths = [uriToPath u | c <- chgs, Just u <- [jField "uri" c >>= jStr]]
      in if null paths then HRReply [] else HRReloadPaths paths st
    Nothing -> HRReply []

-- =========================================================================
-- Top-Level JSON-RPC 2.0 Message Dispatcher
-- =========================================================================

handleMessagePure :: ServerState -> Str -> HandleResult
handleMessagePure st@(ServerState r l ws op lb isShut) rawJson =
  case J.decode (strToChars rawJson) of
    Nothing -> HRReply []
    Just msg ->
      let mId = jField "id" msg
          mMethod = jField "method" msg >>= jStr
          params = case jField "params" msg of { Just p -> p; Nothing -> J.Null }
      in case mMethod of
        Nothing -> HRReply []
        Just method ->
          if strEq method "initialize" then
            case mId of
              Just reqId -> handleInitialize st reqId params
              Nothing -> HRReply []
          else if strEq method "initialized" then HRReply []
          else if strEq method "shutdown" then
            let st1 = ServerState r l ws op lb True
            in case mId of
              Just reqId -> HRUpdate st1 [rpcResult reqId J.Null]
              Nothing -> HRUpdate st1 []
          else if strEq method "exit" then
            HRExit (if isShut then 0 else 1)
          else if strEq method "textDocument/didOpen" then handleDidOpen st params
          else if strEq method "textDocument/didChange" then handleDidChange st params
          else if strEq method "textDocument/didSave" then handleDidSave st params
          else if strEq method "textDocument/didClose" then handleDidClose st params
          else if strEq method "workspace/didChangeWatchedFiles" then handleWatchedFiles st params
          else if strEq method "textDocument/documentSymbol" then
            case mId of { Just reqId -> handleDocumentSymbol st reqId params; Nothing -> HRReply [] }
          else if strEq method "workspace/symbol" then
            case mId of { Just reqId -> handleWorkspaceSymbol st reqId params; Nothing -> HRReply [] }
          else if strEq method "textDocument/definition" then
            case mId of { Just reqId -> handleDefinition st reqId params; Nothing -> HRReply [] }
          else if strEq method "textDocument/references" then
            case mId of { Just reqId -> handleReferences st reqId params; Nothing -> HRReply [] }
          else if strEq method "textDocument/hover" then
            case mId of { Just reqId -> handleHover st reqId params; Nothing -> HRReply [] }
          else if strEq method "textDocument/completion" then
            case mId of { Just reqId -> handleCompletion st reqId params; Nothing -> HRReply [] }
          else if strEq method "textDocument/formatting" then
            case mId of { Just reqId -> handleFormatting st reqId params; Nothing -> HRReply [] }
          else if strEq method "textDocument/prepareRename" then
            case mId of { Just reqId -> handlePrepareRename st reqId params; Nothing -> HRReply [] }
          else if strEq method "textDocument/rename" then
            case mId of { Just reqId -> handleRename st reqId params; Nothing -> HRReply [] }
          else
            -- Unknown notification -> ignore silently; unknown request -> -32601 Method not found
            case mId of
              Just reqId -> HRReply [rpcError reqId (-32601) (strAppend "Method not found: " method)]
              Nothing -> HRReply []
