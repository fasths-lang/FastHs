module Main where

import qualified Data.Map as M
import Fhs.Util (strStartsWith, strEndsWith, strTake, strDrop, strJoin, takeDir, pathJoin)
import Fhs.Version (fastHsVersion)
import Foreign.C.Types (CChar, CInt)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, ptrToAddr)
import Lsp.Index (FileIndex(..), indexFile)
import Lsp.Server
import System.Exit (ExitCode(..), exitWith)

-- =========================================================================
-- FastHs Language Server (fhsls) — LSP 3.17 over stdio for VS Code & Serena
-- =========================================================================

foreign import ccall "fhsls_io_init" cIoInit :: IO ()
foreign import ccall "fhsls_read_message" cReadMessage :: Ptr CChar -> CInt -> IO CInt
foreign import ccall "fhsls_write_message" cWriteMessage :: Ptr CChar -> CInt -> IO CInt
foreign import ccall "fhsls_getcwd" cGetCwd :: Ptr CChar -> CInt -> IO CInt

foreign import ccall "fhsfmt_scan_reset" cScanReset :: IO ()
foreign import ccall "fhsfmt_clear_ignores" cClearIgnores :: IO ()
foreign import ccall "fhsfmt_add_ignore" cAddIgnore :: Ptr CChar -> CInt -> IO ()
foreign import ccall "fhsfmt_scan_path" cScanPath :: Ptr CChar -> CInt -> IO CInt
foreign import ccall "fhsfmt_file_count" cFileCount :: IO CInt
foreign import ccall "fhsfmt_file_at" cFileAt :: CInt -> Ptr CChar -> CInt -> IO CInt
foreign import ccall "fhsfmt_is_dir" cIsDir :: Ptr CChar -> CInt -> IO CInt

getArg0 :: IO Str
getArg0 = IO (\w -> if primArgCount w > 0 then primArgAt 0 w else "fhsls")

withStrBytes :: Str -> (Ptr CChar -> CInt -> IO a) -> IO a
withStrBytes s k = do
  let n = strLen s
  allocaBytes (if n <= 0 then 8 else n) $ \p -> do
    let base = ptrToAddr p
        go i =
          if i >= n then return ()
          else do
            IO (\w -> primPokeI8 (base + i) (ord (strAt s i)) w)
            go (i + 1)
    go 0
    k p (fromIntegral n)

peekStrBytes :: Ptr CChar -> Int -> IO Str
peekStrBytes p n =
  if n <= 0 then return ""
  else do
    let base = ptrToAddr p
        fill buf i =
          if i >= n then return buf
          else do
            b <- IO (\w -> primPeekU8 (base + i) w)
            fill (primStrPoke buf i (chr b)) (i + 1)
    fill (primStrAlloc n) 0

getCurrentDir :: IO Str
getCurrentDir =
  allocaBytes 512 $ \buf -> do
    rc <- cGetCwd buf 512
    let n = fromIntegral rc :: Int
    if n <= 0 then return "." else peekStrBytes buf n

isDirPath :: Str -> IO Bool
isDirPath p = do
  rc <- withStrBytes p (\ptr len -> cIsDir ptr len)
  return ((fromIntegral rc :: Int) == 1)

isAbsPath :: Str -> Bool
isAbsPath p =
  (strLen p >= 1 && strAt p 0 == '/') ||
  (strLen p >= 2 && isAlphaNum (strAt p 0) && strAt p 1 == ':')

toAbsPath :: Str -> Str -> Str
toAbsPath baseDir p =
  if isAbsPath p then p
  else if strStartsWith "./" p then pathJoin baseDir (strDrop 2 p)
  else pathJoin baseDir p

discoverLibDir :: Str -> Str -> IO Str
discoverLibDir rootDir arg0 = do
  envDir <- getEnv "FASTHS_DIR"
  let exeDir = takeDir arg0
      exeParent = takeDir exeDir
      cands =
        (case envDir of { Just d -> [pathJoin d "lib"]; Nothing -> [] }) ++
        [ pathJoin rootDir "lib"
        , pathJoin exeParent "lib"
        , pathJoin exeDir "lib"
        ]
      tryCands [] = return ""
      tryCands (c : cs) = do
        ok <- isDirPath c
        if ok then return c else tryCands cs
  tryCands cands

trimStr :: Str -> Str
trimStr s =
  let n = strLen s
      skipL i = if i < n && (strAt s i == ' ' || strAt s i == '\t' || strAt s i == '\r') then skipL (i + 1) else i
      skipR i = if i > 0 && (strAt s (i - 1) == ' ' || strAt s (i - 1) == '\t' || strAt s (i - 1) == '\r') then skipR (i - 1) else i
      a = skipL 0
      b = skipR n
  in if a >= b then "" else strSlice s a (b - a)

scanHsDir :: Str -> Bool -> IO [Str]
scanHsDir dir useIgnoreFile = do
  if strNull dir then return []
  else do
    cScanReset
    cClearIgnores
    -- Always skip negative compiler tests if present
    withStrBytes "tests/err" (\p n -> cAddIgnore p n)
    when useIgnoreFile $ do
      let ignPath = pathJoin dir ".fhsfmtignore"
      ex <- fileExists ignPath
      when ex $ do
        txt <- readFile ignPath
        let addOne l =
              let t = trimStr l
              in when (not (strNull t) && strAt t 0 /= '#') $
                withStrBytes t (\p n -> cAddIgnore p n)
        mapM_ addOne (lines txt)
    rc <- withStrBytes dir (\p n -> cScanPath p n)
    if (fromIntegral rc :: Int) <= 0 then return []
    else do
      cntC <- cFileCount
      let cnt = fromIntegral cntC :: Int
      allocaBytes 512 $ \buf -> do
        let go i acc =
              if i >= cnt then return (reverse acc)
              else do
                lenC <- cFileAt (fromIntegral i) buf 512
                let len = fromIntegral lenC :: Int
                p <- peekStrBytes buf len
                go (i + 1) (p : acc)
        go 0 []

indexDirIntoState :: Str -> Bool -> Bool -> ServerState -> IO ServerState
indexDirIntoState dir isLib useIgnore st0 = do
  files <- scanHsDir dir useIgnore
  let go [] st = return st
      go (f : fs) st = do
        let absP = toAbsPath dir f
            uri = pathToUri absP
        ex <- fileExists absP
        if not ex then go fs st
        else do
          txt <- readFile absP
          let st1 = if isLib then addLibFile uri absP txt st
                    else addWorkspaceFile uri absP txt st
          go fs st1
  go files st0

isSubPath :: Str -> Str -> Bool
isSubPath child parent =
  strEq child parent || strStartsWith (strAppend parent "/") child

sendRawJson :: Str -> IO ()
sendRawJson jsonStr = do
  _ <- withStrBytes jsonStr (\p n -> cWriteMessage p n)
  return ()

sendReplies :: [Str] -> IO ()
sendReplies = mapM_ sendRawJson

-- Fast zero-allocation-overhead check to extract the JSON-RPC "method" field name
-- so read-only LSP requests can run inside a per-request ephemeral LIFO region!
extractMethodName :: Str -> Str
extractMethodName s =
  let n = strLen s
      needle = "\"method\""
      nl = strLen needle
      findKey i =
        if i + nl >= n then -1
        else if strEq needle (strSlice s i nl) then i + nl
        else findKey (i + 1)
      k = findKey 0
  in if k < 0 then ""
     else
       let skipWsCol i =
             if i < n && (strAt s i == ' ' || strAt s i == '\t' || strAt s i == ':' || strAt s i == '\r' || strAt s i == '\n')
             then skipWsCol (i + 1) else i
           a = skipWsCol k
       in if a < n && strAt s a == '"' then
         let scanEnd i =
               if i >= n then i
               else if strAt s i == '"' then i
               else scanEnd (i + 1)
             b = scanEnd (a + 1)
         in strSlice s (a + 1) (b - (a + 1))
          else ""

isMutatingMethod :: Str -> Bool
isMutatingMethod m =
  strEq m "initialize" ||
  strEq m "shutdown" ||
  strEq m "exit" ||
  strEq m "textDocument/didOpen" ||
  strEq m "textDocument/didChange" ||
  strEq m "textDocument/didSave" ||
  strEq m "textDocument/didClose" ||
  strEq m "workspace/didChangeWatchedFiles"

reloadDiskPaths :: [Str] -> ServerState -> IO ServerState
reloadDiskPaths [] st = return st
reloadDiskPaths (p : ps) st@(ServerState r l ws op lb sh) = do
  let uri = pathToUri p
  if M.member uri op then reloadDiskPaths ps st
  else do
    ex <- fileExists p
    if ex then do
      txt <- readFile p
      let fi = indexFile uri p txt
      sendRawJson (publishDiagsNotification fi)
      reloadDiskPaths ps (ServerState r l (M.insert uri fi ws) op lb sh)
    else do
      -- File deleted: remove from workspace index and clear diagnostics
      let emptyFi = indexFile uri p ""
      sendRawJson (publishDiagsNotification emptyFi)
      reloadDiskPaths ps (ServerState r l (M.delete uri ws) op lb sh)

-- Main LSP event loop.
-- Read-only requests (documentSymbol, workspace/symbol, definition, references,
-- hover, completion, formatting, rename) execute inside a per-request LIFO region
-- so session peak memory stays flat across thousands of requests.
serverLoop :: Str -> Ptr CChar -> Int -> ServerState -> IO ()
serverLoop arg0 readBuf bufCap st = do
  rc <- cReadMessage readBuf (fromIntegral bufCap)
  let len = fromIntegral rc :: Int
  if len == 0 then
    -- Clean EOF on stdin
    let ServerState _ _ _ _ _ isShut = st
    in exitWith (if isShut then ExitSuccess else ExitFailure 0)
  else if len == (-2) then do
    ePutStrLn "fhsls: warning: skipped oversized LSP message"
    serverLoop arg0 readBuf bufCap st
  else if len < 0 then
    exitWith (ExitFailure 1)
  else do
    -- Extract method name directly from buffer before choosing ephemeral vs persistent region
    rawHead <- peekStrBytes readBuf (min len 256)
    let method = extractMethodName rawHead
    if not (isMutatingMethod method) && not (strNull method) then do
      withRegion (64 * 1024 * 1024) $ do
        msgStr <- peekStrBytes readBuf len
        case handleMessagePure st msgStr of
          HRReply replies -> sendReplies replies
          _ -> return ()
      serverLoop arg0 readBuf bufCap st
    else do
      msgStr <- peekStrBytes readBuf len
      case handleMessagePure st msgStr of
        HRExit code ->
          exitWith (if code == 0 then ExitSuccess else ExitFailure code)
        HRReply replies -> do
          sendReplies replies
          serverLoop arg0 readBuf bufCap st
        HRUpdate st1 replies -> do
          sendReplies replies
          serverLoop arg0 readBuf bufCap st1
        HRReloadPaths paths st1 -> do
          st2 <- reloadDiskPaths paths st1
          serverLoop arg0 readBuf bufCap st2
        HRInit newRoot curLib replies -> do
          cwd <- getCurrentDir
          let absRoot = if strNull newRoot then cwd else toAbsPath cwd newRoot
          libDir0 <- if strNull curLib then discoverLibDir absRoot arg0 else return curLib
          let absLib = if strNull libDir0 then "" else toAbsPath cwd libDir0
              stInit = setRootAndLib absRoot absLib st
          stWs <- indexDirIntoState absRoot False True stInit
          stFull <-
            if not (strNull absLib) && not (isSubPath absLib absRoot)
            then indexDirIntoState absLib True False stWs
            else return stWs
          sendReplies replies
          serverLoop arg0 readBuf bufCap stFull

-- =========================================================================
-- CLI Parsing & Entry Point
-- =========================================================================

usageText :: Str
usageText =
  strJoin "\n"
    [ "fhsls — FastHs Language Server (LSP 3.17 over stdio for VS Code & Serena)"
    , ""
    , "Usage:"
    , "  fhsls [--stdio] [--root DIR] [--version] [--help]"
    , ""
    , "Capabilities:"
    , "  - textDocument/documentSymbol (hierarchical symbols + full body ranges)"
    , "  - workspace/symbol (cross-workspace fuzzy symbol search)"
    , "  - textDocument/definition (local, module, qualified, and stdlib)"
    , "  - textDocument/references (scope-aware, token-accurate cross-file)"
    , "  - textDocument/hover (type signatures, module provenance, doc comments)"
    , "  - textDocument/completion (modules, qualified members, in-scope symbols)"
    , "  - textDocument/formatting (built-in fhsfmt formatter)"
    , "  - textDocument/rename & prepareRename (workspace-wide rename)"
    , "  - textDocument/publishDiagnostics (live lex & delimiter checks)"
    ]

versionText :: Str
versionText = strConcat ["fhsls ", fastHsVersion, " (FastHs Language Server, LSP 3.17)"]

parseArgs :: [Str] -> Str -> (Bool, Bool, Str)
parseArgs [] root = (False, False, root)
parseArgs (a : rest) root =
  if strEq a "-h" || strEq a "--help" then (True, False, root)
  else if strEq a "-V" || strEq a "--version" then (False, True, root)
  else if strEq a "--stdio" then parseArgs rest root
  else if strEq a "--root" then
    case rest of
      (d : r2) -> parseArgs r2 d
      [] -> parseArgs [] root
  else if strStartsWith "--root=" a then parseArgs rest (strDrop 7 a)
  else parseArgs rest root

main :: IO ()
main = withRegion (512 * 1024 * 1024) $ do
  args <- getArgs
  arg0 <- getArg0
  let (showHelp, showVer, cliRoot) = parseArgs args ""
  if showHelp then putStrLn usageText
  else if showVer then putStrLn versionText
  else do
    cIoInit
    cwd <- getCurrentDir
    let rootDir = if strNull cliRoot then cwd else toAbsPath cwd cliRoot
    libDir <- discoverLibDir rootDir arg0
    let absLib = if strNull libDir then "" else toAbsPath cwd libDir
        st0 = emptyState rootDir absLib
        msgCap = 4 * 1024 * 1024
    allocaBytes msgCap $ \readBuf ->
      serverLoop arg0 readBuf msgCap st0
