module Main where

import Fhs.Util (strStartsWith, strDrop, strTake, strJoin, parseIntStr)
import Fhs.Version (fastHsVersion)
import Fmt.Format (FmtConfig(..), defaultConfig, formatSource, unifiedDiff)
import Foreign.C.Types (CChar, CInt)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, ptrToAddr)
import System.Exit (ExitCode(..), exitWith)

-- =========================================================================
-- FastHs Built-in Code Formatter (fhsfmt) — One-Command Project Formatter
-- =========================================================================

foreign import ccall "fhsfmt_scan_reset" cScanReset :: IO ()
foreign import ccall "fhsfmt_clear_ignores" cClearIgnores :: IO ()
foreign import ccall "fhsfmt_add_ignore" cAddIgnore :: Ptr CChar -> CInt -> IO ()
foreign import ccall "fhsfmt_scan_path" cScanPath :: Ptr CChar -> CInt -> IO CInt
foreign import ccall "fhsfmt_file_count" cFileCount :: IO CInt
foreign import ccall "fhsfmt_file_at" cFileAt :: CInt -> Ptr CChar -> CInt -> IO CInt
foreign import ccall "fhsfmt_read_stdin_chunk" cReadStdinChunk :: Ptr CChar -> CInt -> IO CInt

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

readStdinAll :: IO Str
readStdinAll = do
  let chunkCap = 65536
  allocaBytes chunkCap $ \buf -> do
    let go acc = do
          rc <- cReadStdinChunk buf (fromIntegral chunkCap)
          let n = fromIntegral rc :: Int
          if n <= 0 then return (strConcat (reverse acc))
          else do
            s <- peekStrBytes buf n
            go (s : acc)
    go []

-- =========================================================================
-- CLI Argument Parsing
-- =========================================================================

data RunMode
  = ModeFormat
  | ModeCheck
  | ModeDiff
  | ModeStdout

-- CliOpts mode useStdin cfg excludes verbose quiet showHelp showVersion targets
data CliOpts = CliOpts RunMode Bool FmtConfig [Str] Bool Bool Bool Bool [Str]

defaultCliOpts :: CliOpts
defaultCliOpts = CliOpts ModeFormat False defaultConfig [] False False False False []

usageText :: Str
usageText =
  strJoin "\n"
    [ "fhsfmt — FastHs built-in code formatter (like cargo fmt)"
    , ""
    , "Usage:"
    , "  fhsfmt [OPTIONS] [PATH...]"
    , ""
    , "Without PATH arguments, recursively formats all .hs files in the current"
    , "directory (skipping .git, bin, build, dist, target, node_modules, etc., and"
    , "patterns listed in .fhsfmtignore)."
    , ""
    , "Options:"
    , "  --check             Check if files are formatted; exit 1 if any would change"
    , "  --diff              Show line diff of changes without modifying files"
    , "  --stdout            Write formatted output to stdout without modifying files"
    , "  -                   Read Haskell source from stdin and write formatted output to stdout"
    , "  --indent N          Spaces per indentation level (default: 2)"
    , "  --max-line N        Line width threshold for splitting data decls (default: 80)"
    , "  --no-sort-imports   Disable alphabetical import sorting"
    , "  --exclude PATH      Exclude a directory name or relative path prefix (repeatable)"
    , "  -v, --verbose       Print every processed file"
    , "  -q, --quiet         Suppress summary output"
    , "  -h, --help          Show this help message"
    , "  -V, --version       Show version"
    ]

versionText :: Str
versionText = strConcat ["fhsfmt ", fastHsVersion, " (FastHs built-in formatter)"]

parseCli :: [Str] -> CliOpts -> Either Str CliOpts
parseCli [] opts = Right opts
parseCli (a : rest) (CliOpts mode useStdin cfg@(FmtConfig ind sortImp maxL) excs verb quiet hlp ver tgts) =
  if strEq a "-h" || strEq a "--help" then
    Right (CliOpts mode useStdin cfg excs verb quiet True ver tgts)
  else if strEq a "-V" || strEq a "--version" then
    Right (CliOpts mode useStdin cfg excs verb quiet hlp True tgts)
  else if strEq a "--check" then
    parseCli rest (CliOpts ModeCheck useStdin cfg excs verb quiet hlp ver tgts)
  else if strEq a "--diff" then
    parseCli rest (CliOpts ModeDiff useStdin cfg excs verb quiet hlp ver tgts)
  else if strEq a "--stdout" then
    parseCli rest (CliOpts ModeStdout useStdin cfg excs verb quiet hlp ver tgts)
  else if strEq a "-" then
    parseCli rest (CliOpts ModeStdout True cfg excs verb quiet hlp ver tgts)
  else if strEq a "--no-sort-imports" then
    parseCli rest (CliOpts mode useStdin (FmtConfig ind False maxL) excs verb quiet hlp ver tgts)
  else if strEq a "-v" || strEq a "--verbose" then
    parseCli rest (CliOpts mode useStdin cfg excs True quiet hlp ver tgts)
  else if strEq a "-q" || strEq a "--quiet" then
    parseCli rest (CliOpts mode useStdin cfg excs verb True hlp ver tgts)
  else if strEq a "--indent" then
    case rest of
      (v : r2) ->
        case parseIntStr v of
          Just n | n >= 1 && n <= 8 ->
            parseCli r2 (CliOpts mode useStdin (FmtConfig n sortImp maxL) excs verb quiet hlp ver tgts)
          _ -> Left (strAppend "invalid --indent value (expected 1..8): " v)
      [] -> Left "missing value after --indent"
  else if strStartsWith "--indent=" a then
    let v = strDrop 9 a
    in case parseIntStr v of
      Just n | n >= 1 && n <= 8 ->
        parseCli rest (CliOpts mode useStdin (FmtConfig n sortImp maxL) excs verb quiet hlp ver tgts)
      _ -> Left (strAppend "invalid --indent value (expected 1..8): " v)
  else if strEq a "--max-line" then
    case rest of
      (v : r2) ->
        case parseIntStr v of
          Just n | n >= 40 && n <= 400 ->
            parseCli r2 (CliOpts mode useStdin (FmtConfig ind sortImp n) excs verb quiet hlp ver tgts)
          _ -> Left (strAppend "invalid --max-line value (expected 40..400): " v)
      [] -> Left "missing value after --max-line"
  else if strStartsWith "--max-line=" a then
    let v = strDrop 11 a
    in case parseIntStr v of
      Just n | n >= 40 && n <= 400 ->
        parseCli rest (CliOpts mode useStdin (FmtConfig ind sortImp n) excs verb quiet hlp ver tgts)
      _ -> Left (strAppend "invalid --max-line value (expected 40..400): " v)
  else if strEq a "--exclude" then
    case rest of
      (p : r2) -> parseCli r2 (CliOpts mode useStdin cfg (excs ++ [p]) verb quiet hlp ver tgts)
      [] -> Left "missing path after --exclude"
  else if strStartsWith "--exclude=" a then
    parseCli rest (CliOpts mode useStdin cfg (excs ++ [strDrop 10 a]) verb quiet hlp ver tgts)
  else if strEq a "--" then
    Right (CliOpts mode useStdin cfg excs verb quiet hlp ver (tgts ++ rest))
  else if strStartsWith "-" a then
    Left (strAppend "unknown option: " a)
  else
    parseCli rest (CliOpts mode useStdin cfg excs verb quiet hlp ver (tgts ++ [a]))

-- =========================================================================
-- Ignore File (.fhsfmtignore) & Recursive Discovery
-- =========================================================================

trimStr :: Str -> Str
trimStr s =
  let n = strLen s
      skipL i = if i < n && (strAt s i == ' ' || strAt s i == '\t' || strAt s i == '\r') then skipL (i + 1) else i
      skipR i = if i > 0 && (strAt s (i - 1) == ' ' || strAt s (i - 1) == '\t' || strAt s (i - 1) == '\r') then skipR (i - 1) else i
      a = skipL 0
      b = skipR n
  in if a >= b then "" else strSlice s a (b - a)

loadIgnoreFile :: Str -> IO ()
loadIgnoreFile path = do
  exists <- fileExists path
  when exists $ do
    txt <- readFile path
    let addLine l =
          let t = trimStr l
          in when (not (strNull t) && strAt t 0 /= '#') $
            withStrBytes t (\p n -> cAddIgnore p n)
    mapM_ addLine (lines txt)

collectTargetFiles :: [Str] -> [Str] -> IO (Either Str [Str])
collectTargetFiles excludes targets = do
  cScanReset
  cClearIgnores
  loadIgnoreFile ".fhsfmtignore"
  mapM_ (\e -> withStrBytes e (\p n -> cAddIgnore p n)) excludes
  let scanTargets = if null targets then ["."] else targets
      scanAll [] = return (Right ())
      scanAll (t : ts) = do
        rc <- withStrBytes t (\p n -> cScanPath p n)
        if (fromIntegral rc :: Int) < 0
          then return (Left (strAppend "path not found: " t))
          else scanAll ts
  res <- scanAll scanTargets
  case res of
    Left err -> return (Left err)
    Right () -> do
      cntC <- cFileCount
      let cnt = fromIntegral cntC :: Int
      allocaBytes 512 $ \buf -> do
        let readAll i acc =
              if i >= cnt then return (Right (reverse acc))
              else do
                lenC <- cFileAt (fromIntegral i) buf 512
                let len = fromIntegral lenC :: Int
                p <- peekStrBytes buf len
                readAll (i + 1) (p : acc)
        readAll 0 []

-- =========================================================================
-- File Processing (Per-File LIFO Region for O(1) Peak Memory!)
-- =========================================================================

-- Result of processing one file: (changed, hadError)
processOneFile :: RunMode -> FmtConfig -> Bool -> Bool -> Str -> IO (Int, Int)
processOneFile mode cfg verbose quiet path =
  withRegion (128 * 1024 * 1024) $ do
    src <- readFile path
    case formatSource cfg src of
      Left err -> do
        ePutStrLn (strConcat ["fhsfmt: ", path, ": ", err])
        return (0, 1)
      Right formatted ->
        let changed = not (strEq src formatted)
        in case mode of
          ModeStdout -> do
            putStr formatted
            return (if changed then 1 else 0, 0)
          ModeCheck -> do
            if changed then
              putStrLn (strAppend "Would reformat: " path)
            else when verbose $
              putStrLn (strAppend "OK: " path)
            return (if changed then 1 else 0, 0)
          ModeDiff -> do
            when changed $ putStr (unifiedDiff path src formatted)
            return (if changed then 1 else 0, 0)
          ModeFormat -> do
            if changed then do
              writeFile path formatted
              when (verbose || not quiet) $
                putStrLn (strAppend "Formatted: " path)
              return (1, 0)
            else do
              when verbose $ putStrLn (strAppend "Unchanged: " path)
              return (0, 0)

-- =========================================================================
-- Entry Point
-- =========================================================================

main :: IO ()
main = withRegion (256 * 1024 * 1024) $ do
  args <- getArgs
  case parseCli args defaultCliOpts of
    Left err -> do
      ePutStrLn (strAppend "fhsfmt: error: " err)
      ePutStrLn "Run 'fhsfmt --help' for usage."
      exitWith (ExitFailure 2)
    Right (CliOpts mode useStdin cfg excludes verbose quiet showHelp showVersion targets) ->
      if showHelp then putStrLn usageText
      else if showVersion then putStrLn versionText
      else if useStdin then do
        src <- readStdinAll
        case formatSource cfg src of
          Left err -> do
            ePutStrLn (strAppend "fhsfmt: <stdin>: " err)
            exitWith (ExitFailure 1)
          Right formatted -> putStr formatted
      else do
        found <- collectTargetFiles excludes targets
        case found of
          Left err -> do
            ePutStrLn (strAppend "fhsfmt: error: " err)
            exitWith (ExitFailure 2)
          Right files ->
            if null files then do
              when (not quiet) $ putStrLn "fhsfmt: no .hs files found"
              return ()
            else do
              let go [] chg errs = return (chg, errs)
                  go (f : fs) chg errs = do
                    (c, e) <- processOneFile mode cfg verbose quiet f
                    go fs (chg + c) (errs + e)
              (changed, errs) <- go files 0 0
              let total = length files
              case mode of
                ModeStdout ->
                  when (errs > 0) $ exitWith (ExitFailure 1)
                ModeCheck -> do
                  when (not quiet) $
                    if changed == 0 && errs == 0 then
                      putStrLn (strConcat ["All ", showInt total, " files are properly formatted."])
                    else
                      putStrLn (strConcat [showInt changed, " of ", showInt total, " files would be reformatted."])
                  when (changed > 0 || errs > 0) $ exitWith (ExitFailure 1)
                ModeDiff -> do
                  when (errs > 0) $ exitWith (ExitFailure 1)
                ModeFormat -> do
                  when (not quiet) $
                    if changed == 0 && errs == 0 then
                      putStrLn (strConcat ["All ", showInt total, " files already formatted."])
                    else
                      putStrLn (strConcat ["Formatted ", showInt changed, " of ", showInt total, " files."])
                  when (errs > 0) $ exitWith (ExitFailure 1)
