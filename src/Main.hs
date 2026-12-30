module Main where
import Fhs.Util
import Fhs.MirAlgebra (algebraNames)
import Fhs.StrMap
import Fhs.CPP
import Fhs.Lexer
import Fhs.Layout
import Fhs.Syntax
import Fhs.Parser
import Fhs.Loader
import Fhs.Rename
import Fhs.Types
import Fhs.Desugar
import Fhs.Infer
import Fhs.Dependent (Plan, prepareDependent, checkDependent, indexFamilies, dependentDisplay)
import Fhs.Effects (checkBoundaries)
import Fhs.Spec
import Fhs.Mir
import Fhs.MirCheck
import Fhs.MirMemory (Budgets, checkBudgets)
import Fhs.MirOpt
import Fhs.MirBounds (indexedBounds)
import Fhs.LLVM
import Fhs.Repl
import Fhs.Design (emitDesign)
import Fhs.Version (fastHsVersion, versionRequested)

data ReplMode
  = ReplNone
  | ReplEval
  | ReplCheck
  | ReplDesign
  | ReplType Str
  | ReplKind Str
  | ReplInfo Str
  | ReplBrowse Str

-- Per-frame byte limit and optional recursion budget. Zero means disabled.
data NativeStack = NativeStack Int Int

-- Opts: (mirPasses, incDirs, cppDefs, linkExtras, outPath, optLevel, onlyLL, nativeStack, poolSize, dumpToks, dumpAst, dumpCore, dumpFirst, dumpMir, warnAll, selfTest, replMode, replLoads, replRegion, target, safe)
data Opts = Opts (Maybe [Str]) [Str] [(Str, Str)] [Str] (Maybe Str) Int Bool NativeStack (Maybe Int) Bool Bool Bool Bool Bool Bool Bool ReplMode [Str] Int (Maybe Str) Bool

defaultOpts :: Opts
defaultOpts = Opts Nothing [] [] [] Nothing 2 False (NativeStack 65536 0) Nothing False False False False False False False ReplNone [] 268435456 Nothing False

usage :: Str
usage = "usage: fhs [verify|--incremental] [--allow-io] [--legacy-regions] [--json] [--contract=FILE] [--entry=EXPORT] [--require-contracts] [--z3-timeout-ms=N] [--resources] [--resource-contract=FILE] [--resource-entry=NAME] [--bounded] [--no-alloc] [--no-blocking] [--max-memory=N] [--max-static=N] [--max-stack=N] [--max-region=N] [--max-region-depth=N] [--max-call-depth=N] [--safe] [-iDIR]... [-DNAME[=VAL]]... [-lLIB]... [-LDIR]... [-o OUT] [-O0|-O1|-O2] [--profile-use=FILE] [--no-list-fusion] [--reassociate-fp] [--mir-passes=none|all|PASS,...] [-march=native|x86-64|x86-64-v3|x86-64-v4] [-S] [-Wall] [--max-frame=N] [--recursion-limit=N] [--pool=BYTES] [--dump-tokens|--dump-ast|--dump-core|--dump-first|--dump-mir] [--selftest-mircheck] FILE.hs|FILE.lhs|Module [EXTRA.c|EXTRA.o]..."

isLinkExtraFile :: Str -> Bool
isLinkExtraFile s =
  strEndsWith ".c" s || strEndsWith ".o" s || strEndsWith ".a" s || strEndsWith ".so" s || strEndsWith ".dylib" s

parseDefArg :: Str -> (Str, Str)
parseDefArg s =
  let eq = strIndexOf '=' s
  in if eq < 0 then (s, "1") else (strTake eq s, strDrop (eq + 1) s)

parseRecursionLimit :: Str -> Int
parseRecursionLimit s =
  case (if strLen s <= 5 then parseIntStr s else Nothing) of
    Just n | n >= 1 && n <= 25599 && strEq s (showInt n) -> n
    _ -> die "expected --recursion-limit=N with N in 1..25599"

parseArgs :: [Str] -> Opts -> Opts
parseArgs [] o = o
parseArgs (a : rest) o@(Opts mir incs defs extras out lvl onlyLL mf@(NativeStack frame depth) pool dTok dAst dCore dFirst dMir wAll st rMode rLoads rReg tgt safe) =
  if strEq a "--safe" then parseArgs rest (Opts mir incs defs extras out lvl onlyLL mf pool dTok dAst dCore dFirst dMir wAll st rMode rLoads rReg tgt True)
  else if strStartsWith "--mir-passes=" a then
    case mir of
      Just _ -> die "multiple --mir-passes options"
      Nothing ->
        let names = strDrop 13 a
            passes = if strEq names "all" then mirPassNames
                     else if strEq names "none" then []
                     else splitFfiSep ',' names
        in if strNull names || not (all (\p -> elemStr p mirPassNames) passes)
           then die (strAppend "expected --mir-passes=none, all or a subset of " (strJoin "," mirPassNames))
           else parseArgs rest (Opts (Just passes) incs defs extras out lvl onlyLL mf pool dTok dAst dCore dFirst dMir wAll st rMode rLoads rReg tgt safe)
  else if strEq a "-o" then
    case rest of
      (p : rest2) -> parseArgs rest2 (Opts mir incs defs extras (Just p) lvl onlyLL mf pool dTok dAst dCore dFirst dMir wAll st rMode rLoads rReg tgt safe)
      []          -> die "missing argument after -o"
  else if strEq a "-O0" then parseArgs rest (Opts mir incs defs extras out 0 onlyLL mf pool dTok dAst dCore dFirst dMir wAll st rMode rLoads rReg tgt safe)
  else if strEq a "-O1" then parseArgs rest (Opts mir incs defs extras out 1 onlyLL mf pool dTok dAst dCore dFirst dMir wAll st rMode rLoads rReg tgt safe)
  else if strEq a "-O2" then parseArgs rest (Opts mir incs defs extras out 2 onlyLL mf pool dTok dAst dCore dFirst dMir wAll st rMode rLoads rReg tgt safe)
  else if strEq a "-S"  then parseArgs rest (Opts mir incs defs extras out lvl True mf pool dTok dAst dCore dFirst dMir wAll st rMode rLoads rReg tgt safe)
  else if strEq a "-Wall" then parseArgs rest (Opts mir incs defs extras out lvl onlyLL mf pool dTok dAst dCore dFirst dMir True st rMode rLoads rReg tgt safe)
  else if strEq a "--dump-tokens" then parseArgs rest (Opts mir incs defs extras out lvl onlyLL mf pool True dAst dCore dFirst dMir wAll st rMode rLoads rReg tgt safe)
  else if strEq a "--dump-ast"    then parseArgs rest (Opts mir incs defs extras out lvl onlyLL mf pool dTok True dCore dFirst dMir wAll st rMode rLoads rReg tgt safe)
  else if strEq a "--dump-core"   then parseArgs rest (Opts mir incs defs extras out lvl onlyLL mf pool dTok dAst True dFirst dMir wAll st rMode rLoads rReg tgt safe)
  else if strEq a "--dump-first"  then parseArgs rest (Opts mir incs defs extras out lvl onlyLL mf pool dTok dAst dCore True dMir wAll st rMode rLoads rReg tgt safe)
  else if strEq a "--dump-mir"    then parseArgs rest (Opts mir incs defs extras out lvl onlyLL mf pool dTok dAst dCore dFirst True wAll st rMode rLoads rReg tgt safe)
  else if strEq a "--selftest-mircheck" then parseArgs rest (Opts mir incs defs extras out lvl onlyLL mf pool dTok dAst dCore dFirst dMir wAll True rMode rLoads rReg tgt safe)
  else if strEq a "--repl-eval"  then parseArgs rest (Opts mir incs defs extras out lvl onlyLL mf pool dTok dAst dCore dFirst dMir wAll st ReplEval rLoads rReg tgt safe)
  else if strEq a "--repl-check" then parseArgs rest (Opts mir incs defs extras out lvl onlyLL mf pool dTok dAst dCore dFirst dMir wAll st ReplCheck rLoads rReg tgt safe)
  else if strEq a "--design-ast" then parseArgs rest (Opts mir incs defs extras out lvl onlyLL mf pool dTok dAst dCore dFirst dMir wAll st ReplDesign rLoads rReg tgt safe)
  else if strStartsWith "--repl-type=" a then parseArgs rest (Opts mir incs defs extras out lvl onlyLL mf pool dTok dAst dCore dFirst dMir wAll st (ReplType (strDrop 12 a)) rLoads rReg tgt safe)
  else if strStartsWith "--repl-kind=" a then parseArgs rest (Opts mir incs defs extras out lvl onlyLL mf pool dTok dAst dCore dFirst dMir wAll st (ReplKind (strDrop 12 a)) rLoads rReg tgt safe)
  else if strStartsWith "--repl-info=" a then parseArgs rest (Opts mir incs defs extras out lvl onlyLL mf pool dTok dAst dCore dFirst dMir wAll st (ReplInfo (strDrop 12 a)) rLoads rReg tgt safe)
  else if strStartsWith "--repl-browse=" a then parseArgs rest (Opts mir incs defs extras out lvl onlyLL mf pool dTok dAst dCore dFirst dMir wAll st (ReplBrowse (strDrop 14 a)) rLoads rReg tgt safe)
  else if strStartsWith "--repl-load=" a then
    let p = strDrop 12 a
    in parseArgs rest (Opts mir incs defs extras out lvl onlyLL mf pool dTok dAst dCore dFirst dMir wAll st rMode (rLoads ++ [p]) rReg tgt safe)
  else if strStartsWith "--repl-region=" a then
    case parseIntStr (strDrop 14 a) of
      Just n  -> parseArgs rest (Opts mir incs defs extras out lvl onlyLL mf pool dTok dAst dCore dFirst dMir wAll st rMode rLoads n tgt safe)
      Nothing -> die (strAppend "invalid --repl-region value: " a)
  else if strStartsWith "-i" a then
    let d = strDrop 2 a
    in if strNull d then parseArgs rest o
       else parseArgs rest (Opts mir (incs ++ [d]) defs extras out lvl onlyLL mf pool dTok dAst dCore dFirst dMir wAll st rMode rLoads rReg tgt safe)
  else if strStartsWith "-D" a then
    let d = strDrop 2 a
    in if strNull d then parseArgs rest o
       else parseArgs rest (Opts mir incs (defs ++ [parseDefArg d]) extras out lvl onlyLL mf pool dTok dAst dCore dFirst dMir wAll st rMode rLoads rReg tgt safe)
  else if strStartsWith "-march=" a then
    if not (elemStr a ["-march=native","-march=x86-64","-march=x86-64-v3","-march=x86-64-v4"])
       then die (strAppend "unsupported CPU target: " a)
    else if any (strStartsWith "-march=") extras then die "multiple CPU targets"
    else parseArgs rest (Opts mir incs defs (a : extras) out lvl onlyLL mf pool dTok dAst dCore dFirst dMir wAll st rMode rLoads rReg tgt safe)
  else if strStartsWith "-l" a || strStartsWith "-L" a || strStartsWith "-Wl," a then
    parseArgs rest (Opts mir incs defs (extras ++ [a]) out lvl onlyLL mf pool dTok dAst dCore dFirst dMir wAll st rMode rLoads rReg tgt safe)
  else if strStartsWith "-o" a then
    parseArgs rest (Opts mir incs defs extras (Just (strDrop 2 a)) lvl onlyLL mf pool dTok dAst dCore dFirst dMir wAll st rMode rLoads rReg tgt safe)
  else if strStartsWith "--max-frame=" a then
    case parseIntStr (strDrop 12 a) of
      Just n  -> parseArgs rest (Opts mir incs defs extras out lvl onlyLL (NativeStack n depth) pool dTok dAst dCore dFirst dMir wAll st rMode rLoads rReg tgt safe)
      Nothing -> die (strAppend "invalid --max-frame value: " a)
  else if strStartsWith "--recursion-limit=" a || strEq a "--recursion-limit" then
    if depth /= 0 then die "multiple --recursion-limit options"
    else let n = parseRecursionLimit (strDrop 18 a)
         in parseArgs rest (Opts mir incs defs extras out lvl onlyLL (NativeStack frame n) pool dTok dAst dCore dFirst dMir wAll st rMode rLoads rReg tgt safe)
  else if strStartsWith "--pool=" a then
    case parseIntStr (strDrop 7 a) of
      Just n  -> parseArgs rest (Opts mir incs defs extras out lvl onlyLL mf (Just n) dTok dAst dCore dFirst dMir wAll st rMode rLoads rReg tgt safe)
      Nothing -> die (strAppend "invalid --pool value: " a)
  else if strStartsWith "-" a then
    die (strAppend "unknown option: " a)
  else if isLinkExtraFile a then
    parseArgs rest (Opts mir incs defs (extras ++ [a]) out lvl onlyLL mf pool dTok dAst dCore dFirst dMir wAll st rMode rLoads rReg tgt safe)
  else
    case tgt of
      Nothing -> parseArgs rest (Opts mir incs defs extras out lvl onlyLL mf pool dTok dAst dCore dFirst dMir wAll st rMode rLoads rReg (Just a) safe)
      Just _  -> die (strAppend "multiple input files: " a)

-- The runtime supplies the host at execution time, so all hosts emit the same IR.
primHostPlatform :: World -> Int
primHostPlatform = _primitive "fast.hostPlatform"

hostPath :: Bool -> Str -> Str
hostPath windows path =
  if windows && strIndexOf '\\' path >= 0
  then strFromChars (map (\c -> if c == '\\' then '/' else c) (strToChars path))
  else path

outputPaths :: Bool -> Str -> (Str, Str)
outputPaths windows arg =
  let ll = strEndsWith ".ll" arg
      n = strLen arg
      exe = windows && n >= 4 && strAt arg (n - 4) == '.'
            && orI (ord (strAt arg (n - 3))) 32 == ord 'e' && orI (ord (strAt arg (n - 2))) 32 == ord 'x'
            && orI (ord (strAt arg (n - 1))) 32 == ord 'e'
      base = if ll || exe then dropExt arg else arg
  in (if ll then arg else strAppend base ".ll",
      if windows && not exe then strAppend base ".exe" else if ll then base else arg)

linkFlags :: Int -> Maybe Int -> [Str]
linkFlags host pool =
  if host == 1 then ["-Wl,-dead_strip", "-Wl,-stack_size,0x10000000"]
  else if host == 2 then ["-fms-runtime-lib=dll", "-Wl,/nodefaultlib:libcmt", "-Xlinker", "/OPT:REF", "-Xlinker", "/STACK:268435456"]
  else ["-Wl,--gc-sections"] ++
       (case pool of
          Just sz -> if host == 0 && sz >= 2147483648 then ["-mcmodel=medium", "-no-pie"] else []
          Nothing -> [])

hostCppDefs :: Int -> [(Str, Str)]
hostCppDefs host =
  if host == 2 then [("mingw32_HOST_OS", "1"), ("_WIN32", "1")]
  else if host == 1 then [("darwin_HOST_OS", "1"), ("__APPLE__", "1")]
  else [("linux_HOST_OS", "1"), ("__linux__", "1")]

winAutoLibs :: StrMap () -> [Str]
winAutoLibs calls =
  let needWs2 = smMember "WSAStartup" calls || smMember "closesocket" calls
      needBcr = smMember "BCryptGenRandom" calls
  in (if needWs2 then ["-lws2_32"] else []) ++ (if needBcr then ["-lbcrypt"] else [])

foreign import ccall "fhs_target_x64" fhsTargetX64 :: Int -> IO Int
foreign import ccall "fhs_ensure_msvc_env" fhsEnsureMsvcEnv :: IO ()

discoverFastHsDir :: Bool -> IO Str
discoverFastHsDir windows = do
  mDir <- getEnv "FASTHS_DIR"
  case mDir of
    Just d | not (strNull d) -> return (hostPath windows d)
    _ -> do
      arg0 <- IO (\w -> if primArgCount w > 0 then primArgAt 0 w else "")
      let p0 = hostPath windows arg0
          parent = takeDir (takeDir p0)
      hasParent <- if strNull p0 || strEq parent "." then return False
                   else fileExists (pathJoin parent "lib/FastPrelude.hs")
      if hasParent then return parent else return "."

-- The verifier owns the only invocation of clang. It links a private copy
-- of the proved bytes and publishes the executable only after a successful link.
verifyBuild :: Bool -> Str -> Str -> Str -> [Str] -> [Str] -> IO ()
verifyBuild windows fastHsDir source llPath flags clangArgs = do
  arg0 <- IO (\w -> if primArgCount w > 0 then primArgAt 0 w else "")
  let parent = takeDir (takeDir (hostPath windows arg0))
      verifier = "tools/verify/driver.py"
      adjacent = pathJoin parent verifier
      python = if windows then "python" else "python3"
  installed <- if strNull arg0 || strEq parent "." then return False else fileExists adjacent
  when (strIndexOf '/' (hostPath windows arg0) < 0 && strEq fastHsDir ".") $ do
    configured <- getEnv "FASTHS_DIR"
    case configured of
      Just d | not (strNull d) -> return ()
      _ -> die "Set FASTHS_DIR to the trusted FastHs installation when invoking fhs on PATH"
  let driver = if installed then adjacent else pathJoin fastHsDir verifier
  rc <- system ([python,"-I","-B",driver,strAppend "--source=" source,strAppend "--ir=" llPath]
                ++ flags ++ ["--"] ++ clangArgs)
  when (rc == 127) $ ePutStrLn "FastHs needs Python 3, z3-solver and clang to build executables"
  when (rc /= 0) $ exitWith rc

linkAndEmit :: [Str] -> Str -> [Str] -> NativeStack -> Int -> Bool -> Str -> Str -> Int -> Bool -> Maybe Int -> [Str] -> Maybe Str -> MProg -> IO Str
linkAndEmit flags source passes (NativeStack mf depth) host windows fastHsDir rtDir lvl onlyLL mPool extras out mprog = do
  targetX64 <- fhsTargetX64 0
  let outArg = case out of { Just p -> path p; Nothing -> if windows then "a.exe" else "a.out" }
      path = hostPath windows
      (llPath, binPath) = outputPaths windows outArg
      x64 = targetX64 == 1
      width = if lvl < 2 then 0
              else if elemStr "-march=x86-64-v4" extras then 8
              else if elemStr "-march=x86-64-v3" extras then 4
              else if elemStr "-march=x86-64" extras || not x64 then 2
              else if elemStr "-march=native" extras then 4
              else 1
  when (not x64 && any (strStartsWith "-march=x86-64") extras) $
    die "x86-64 target requires an x86-64 host"
  calls <- emitLLVMToFile passes mf depth width rtDir llPath mprog
  let verifyOnly = elemStr "--verify-only" flags
  if not onlyLL then do
    cc <- getEnv "CLANG"
    let rtSrc = pathJoin rtDir "fastrt.c"
        rtObj = pathJoin rtDir "fastrt.o"
        clang0 = case cc of { Just c -> c; Nothing -> "clang" }
    let sites = parallelSites (mpFuns mprog)
        views = smMember "fast.fileView" calls || smMember "fast.fileWindow" calls ||
                any (\(mode, _) -> parReadsWindows mode) sites
    useObj <- case mPool of
                Nothing -> if views then return False else fileExists rtObj
                _       -> return False
    let kuda = smMember "fast_kuda_begin" calls
        archive = pathJoin fastHsDir "build/libkuda.a"
        custom = elemStr "-lkuda" extras || any (strEndsWith "libkuda.a") extras
        threaded = not (null sites)
        parObj = pathJoin rtDir "parallel.o"
    when (kuda && not custom) $ do
      when (host /= 0) $ die "Control.KUDA currently requires Linux or WSL2"
      built <- fileExists archive
      when (not built) $ die "Control.KUDA requires the optional library. Run make kuda in the FastHs directory."
    useParObj <- if threaded then fileExists parObj else return False
    let rtPath = if useObj then rtObj else rtSrc
        poolArgs =
          case mPool of
            Just sz -> [strConcat ["-DFAST_POOL_SIZE=", showInt sz, "ULL"]]
            Nothing -> []
        autoLibs = if windows then winAutoLibs calls
                   else if kuda then (if custom then [] else [archive]) ++ ["-ldl", "-lm", "-pthread"]
                   else []
        parallelArgs = if threaded then [if useParObj then parObj else pathJoin rtDir "parallel.c"] ++
                                         (if windows then [] else ["-pthread"])
                       else []
        clangArgs =
          [clang0, strAppend "-O" (showInt lvl), "-Wno-override-module", "-fno-stack-protector", "-fno-builtin",
           "-ffunction-sections", "-fdata-sections"]
          ++ linkFlags host mPool ++ poolArgs ++ (if views then ["-DFAST_FILE_VIEWS"] else [])
          ++ [llPath, rtPath] ++ parallelArgs ++ extras ++ autoLibs ++ ["-o", binPath]
    if windows then fhsEnsureMsvcEnv else return ()
    let verified = if depth == 0 then flags else strAppend "--recursion-limit=" (showInt depth) : flags
    verifyBuild windows fastHsDir source llPath verified clangArgs
    if verifyOnly then return llPath else do
      built <- fileExists binPath
      when (not built) $ die "verified build did not produce an executable"
      return binPath
  else return llPath

-- Options and the host are immutable throughout a session. Only parsed
-- modules and checked MIR are retained. LLVM generation and linking always
-- run, including the runtime, FFI inputs, target flags and toolchain.
-- List fusion, floating reassociation, deprecated IO, legacy region defaults.
data Tuning = Tuning Bool Bool Bool Bool (Maybe Str)
data Build = Build [Str] Opts [Str] Int Str Str (StrMap Str) [Str] Str Tuning

-- Keep the row-checker's worklist and specialization metadata out of the
-- incremental cache. A rejected operation cannot disappear through DCE.
verifyRows :: Str -> CoreProg -> Memo -> MProg -> IO ()
verifyRows prefix cp memo prog = do
  space <- verifierSpace
  withRegion space $ do
    case checkMirRows (mirRowPlan prefix cp memo) prog of
      Left err -> die err
      Right () -> return ()

-- The prelude implements Effect using IO. An identically named module in
-- a user's include directory has no installed-library privileges.
sourcePolicies :: Bool -> Str -> [Module] -> ([Module],Budgets)
sourcePolicies allow prefix mods =
  let collect (clean,limits) (Module loc name exports imports decls) =
        let installed = isTrustedLibrary prefix (qualName name "module") loc
            add state@(ds,m) decl = case decl of
              DLegacyIO l ->
                if installed || allow then state
                else dieLoc l "IO is deprecated. Use Effect [Console] or another explicit effect row, or compile with --allow-io."
              DBudget l f n ->
                let g = qualName name f
                in if smMember g m then dieLoc l (strAppend "duplicate resource pragma on " g)
                   else (ds,smInsert g (l,n) m)
              _ -> (decl:ds,m)
            (ds,next) = foldl add ([],limits) decls
        in (Module loc name exports imports (reverse ds):clean,next)
      (rev,budgets) = foldl collect ([],smEmpty) mods
  in (reverse rev,budgets)

checkLegacyTypes :: Bool -> Str -> [Module] -> CoreProg -> IO ()
checkLegacyTypes allow prefix mods cp =
  let installed = smFromList [(src,()) | Module l@(SLoc src _ _) m _ _ _ <- mods,
                                         isTrustedLibrary prefix (qualName m "module") l]
      visit (g,(l@(SLoc path _ _),_)) = case cpEffectSig cp g of
        Just (Scheme _ _ ty) | not (smMember path installed) &&
                               elemStr "FastPrelude.IO" (collectTConNames ty) ->
          dieLoc l (strConcat [g," has deprecated unrestricted IO. Use an explicit Effect row or compile with --allow-io."])
        _ -> return ()
  in if allow then return () else mapM_ visit (smToList (tblFcns (cpTables cp)))

-- Bind the training data to the exact unoptimized MIR text. Profile
-- records contain no executable directives, counters or inferred facts.
profileFunctions :: Maybe Str -> [Str] -> MProg -> IO [Str]
profileFunctions Nothing _ _ = return []
profileFunctions (Just path) passes prog@(MProg _ fs _ _) = do
  when (not (elemStr "demand" passes)) $ die "--profile-use requires the demand pass"
  raw <- readFile path
  let header = takeWhile (not . strNull) (lines raw)
      offset = strLen (unlines header) + 1
      valid s = elemStr s (map mfName fs)
      unique [] = True
      unique (n:ns) = not (elemStr n ns) && unique ns
  case header of
    "FHS-PGO-1":names | not (null names) && length names <= 256 &&
        unique names && all valid names && strStartsWith (strAppend (unlines header) "\n") raw &&
        strEq (strDrop offset raw) (showMProg prog) -> return names
    _ -> die "invalid or stale FastHs profile"

checkedPipeline :: Bool -> Maybe Str -> Bool -> Bool -> Budgets -> Str -> Plan -> CoreProg -> Memo -> Opts -> [Str] -> MProg -> IO MProg
checkedPipeline fusion profile reassoc legacy budgets prefix indices cp memo (Opts mir _ _ _ _ lvl _ (NativeStack mf _) _ _ _ _ _ _ _ _ _ _ _ _ safe) passes input = do
  verifyRows prefix cp memo input
  -- Use checked index contracts at -O2 or with explicit bounds.
  -- The closed resource profile retains its existing pass selection.
  let byIndex = case mir of
        Nothing -> lvl >= 2 && not safe
        Just ps -> elemStr "bounds" ps
  hot <- profileFunctions profile passes input
  output <- runMirPipeline fusion hot mf safe passes (reassoc && lvl >= 2) byIndex (indexedBounds indices cp memo) input
  if null passes then return () else verifyRows prefix cp memo output
  -- Merging can erase a source identity. Check those inputs before
  -- coalescing them as well as the emitted program.
  when (elemStr "merge" passes || elemStr "mutual" passes) $
    checkBudgets legacy budgets prefix cp memo passes mf input
  checkBudgets legacy budgets prefix cp memo passes mf output
  return output

frontEnd :: Build -> Str -> [Module] -> IO MProg
frontEnd (Build _ options@(Opts _ _ _ _ _ _ _ _ _ _ _ dCore dFirst dMir wAll _ _ _ _ _ _)
                passes _ fastHsDir _ _ _ _ (Tuning fusion reassoc allow legacy profile)) mainMod sources = do
  let libPrefix = strAppend (pathJoin fastHsDir "lib") "/"
      (mods,budgets) = sourcePolicies allow libPrefix sources
      (rmods,indices) = prepareDependent libPrefix (renameProgram mods)
      tbl   = checkBoundaries libPrefix rmods (buildTables rmods)
      cprog = checkDependent libPrefix indices (inferAllGlobals libPrefix tbl)
      mainId = qualName mainMod "main"
  checkLegacyTypes allow libPrefix mods cprog
  -- Keep the expensive arguments inside the selected branch. Application
  -- is strict even when the resulting IO action would never be executed.
  if wAll then mapM_ ePutStrLn (checkPatternWarnings (tbl,indexFamilies indices) mainMod rmods) else return ()
  if dCore then do
    putStrLn (strConcat ["core: ", mainMod, " (", showInt (length rmods), " modules, ", showInt (smSize (cpGlobals cprog)), " globals)"])
    case (cpEffectSig cprog mainId, lookupGlobalCore cprog mainId) of
      (Just (Scheme tvs _ ty), Just (_, e)) ->
        putStrLn (strConcat [mainId, " :: ", if null tvs then "" else strConcat ["forall ", strJoin " " tvs, ". "], showTy ty, "\n", showCoreExp e])
      _ ->
        putStrLn (strConcat ["(no main defined in ", mainMod, ")"])
  else return ()
  let (fprog,memo) = specializeProgram fusion cprog mainMod
  if dFirst then putStr (showFProg fprog) else return ()
  mprog <- checkedPipeline fusion profile reassoc legacy budgets libPrefix indices cprog memo options passes (lowerProgram fprog)
  if dMir then putStr (showMProg mprog) else return ()
  return mprog

emitProgram :: Build -> MProg -> IO ()
emitProgram (Build flags (Opts _ _ _ extras out lvl onlyLL mf pool _ _ _ _ _ _ _ _ _ _ _ safe)
                   passes host fastHsDir rtDir _ dirs target _) prog = do
  (source,_) <- rootPath dirs fastHsDir target
  let verified = if safe then "--safe-mir":flags else flags
  _ <- linkAndEmit verified source passes mf host (host == 2) fastHsDir rtDir lvl onlyLL pool extras out prog
  return ()

nextRequest :: IO Bool
nextRequest = do
  cmd <- IO (primHGetLine 0)
  if strLen cmd < 0 || strEq cmd "quit" then return False
  else if strEq cmd "build" then return True
  else die "incremental mode expects build or quit on stdin"

-- No object crosses a region boundary on an eviction. Unchanged builds
-- reclaim emission and dependency-check scratch on every request.
serveRequest :: Build -> Str -> Entries -> Int -> Bool -> MProg -> IO Int
serveRequest build@(Build _ (Opts _ _ _ _ _ _ _ _ _ _ _ dc df dm warn _ _ _ _ _ _)
                          _ _ fastHsDir _ defs dirs target _) root entries hits hot prog = do
  emitProgram build prog
  putStrLn (strConcat ["built modules=",showInt (smSize entries)," reused=",showInt hits,
                       " mir=",if hot then "hit" else "miss"])
  IO primFlush
  again <- nextRequest
  if not again then return 0
  else if dc || df || dm || warn then return 1
  else do
    ok <- graphCurrent defs dirs fastHsDir target root entries
    return (if ok then 2 else 1)

serveProgram :: Build -> Str -> Entries -> Int -> Bool -> MProg -> IO Bool
serveProgram build root entries hits hot prog = do
  space <- verifierSpace
  status <- withRegion space (serveRequest build root entries hits hot prog)
  if status == 2 then serveProgram build root entries (smSize entries) True prog
  else return (status == 1)

compileRevision :: Build -> Str -> [Module] -> Entries -> Int -> IO Bool
compileRevision build root mods entries hits = do
  prog <- frontEnd build root mods
  serveProgram build root entries hits False prog

-- Only parser trees survive a changed revision. Check available space
-- and periodically discard the entire module arena, including old versions.
revisions :: Build -> Entries -> Int -> IO Bool
revisions build@(Build _ (Opts _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ safe)
                       _ _ fastHsDir _ defs dirs target _) previous count = do
  (root,mods,cache) <- loadProgram safe defs dirs fastHsDir target (Cache previous smEmpty 0)
  case cache of
    Cache _ entries hits -> do
      space <- verifierSpace
      again <- withRegion space (compileRevision build root mods entries hits)
      if not again then return False
      else if count >= 15 || space < 2800*1024*1024 then return True
      else revisions build entries (count+1)
    Uncached -> die "internal error: missing module cache"

session :: Build -> IO ()
session build = do
  space <- verifierSpace
  again <- withRegion space (revisions build smEmpty 0)
  when again (session build)

validateSafe :: Opts -> IO ()
validateSafe (Opts _ _ defs extras _ _ _ _ _ dTok dAst _ _ _ _ _ rMode _ _ _ _) = do
  case rMode of
    ReplNone -> return ()
    _ -> die "--safe requires ordinary compilation"
  when (dTok || dAst || not (null defs) || any (\a -> not (strStartsWith "-march=" a)) extras) $
    die "--safe rejects parser-only modes, CPP overrides and external link inputs"

compilePipeline :: Tuning -> [Str] -> Bool -> Opts -> Str -> IO ()
compilePipeline tuning@(Tuning fusion reassoc allow legacy profile) flags incremental opts@(Opts mir incs defs extras out lvl onlyLL stack mPool dTok dAst dCore dFirst dMir wAll _ rMode rLoads rReg _ safe) input = do
  when (not (null flags)) $ do
    when (onlyLL || dTok || dAst) $ die "verification needs full compilation without -S"
    when (elemStr "--json" flags && (dCore || dFirst || dMir || incremental)) $
      die "--json requires a single build without dumps"
    case rMode of
      ReplNone -> return ()
      _ -> die "verification options require ordinary compilation"
  when incremental $ case rMode of
    ReplNone -> when (dTok || dAst) $ die "--incremental requires a full compilation"
    _ -> die "--incremental is unavailable in REPL mode"
  when safe (validateSafe opts)
  host <- IO primHostPlatform
  let windows = host == 2
      path = hostPath windows
      target = path input
      -- Keep resource contracts on their established allocation model.
      passesFor closed = case mir of
        Just ps -> ps
        Nothing | lvl < 2 -> []
        Nothing | closed -> "sink" : algebraNames
        Nothing -> ["bounds","sink","escape","stack","reuse","update","regions","demand"] ++ algebraNames
      cppDefs = initCppDefs (hostCppDefs host ++ defs)
  if dTok || dAst then do
    rawSrc0 <- readFile target
    let rawSrc = if strEndsWith ".lhs" target then unlitSource target rawSrc0 else rawSrc0
    src <- preprocessSource cppDefs target rawSrc
    let toks = applyLayout (lexSource target src)
    if dTok then mapM_ (\t -> putStrLn (showToken t)) toks else return ()
    if dAst then putStrLn (showModuleSummary (parseModule toks)) else return ()
  else do
    fastHsDir <- discoverFastHsDir windows
    let libPrefix = strAppend (pathJoin fastHsDir "lib") "/"
        rtDir = pathJoin fastHsDir "rt"
    case rMode of
      ReplNone -> do
        requested <- if incremental then nextRequest else return True
        when requested $ do
          let dirs = map path incs
          (source,_) <- rootPath dirs fastHsDir target
          let policy = strAppend source ".resources.json"
          adjacent <- if onlyLL then return False else fileExists policy
          -- Pin discovered policies for the entire session. The verifier also
          -- checks resolved paths on every build, including MIR cache hits.
          let checked = if adjacent then strAppend "--resource-contract=" policy:flags else flags
              options = if adjacent then parseArgs ["--safe"] opts else opts
              build = Build checked options (passesFor (safe || adjacent)) host fastHsDir rtDir cppDefs dirs target tuning
          when (adjacent && not safe) (validateSafe options)
          if incremental then session build
          else do
            (mainMod, mods, _) <- loadProgram (safe || adjacent) cppDefs dirs fastHsDir target Uncached
            prog <- frontEnd build mainMod mods
            emitProgram build prog
      _ -> do
        (mainMod, sources, loadedMods) <- loadProgramWithPreloads cppDefs (map path incs) fastHsDir (map path rLoads) target
        let (mods,budgets) = sourcePolicies allow libPrefix sources
            (renamed, expMap, scopes) = renameProgramWithScopes mods
            (rmods,indices) = prepareDependent libPrefix renamed
            tbl = checkBoundaries libPrefix rmods (buildTables rmods)
        case rMode of
          ReplDesign -> do
            let cprog = checkDependent libPrefix indices (inferAllGlobals libPrefix tbl)
            emitDesign libPrefix mainMod renamed expMap (dependentDisplay indices renamed) cprog
          ReplKind q ->
            let _ = checkDependent libPrefix indices (inferAllGlobals libPrefix tbl)
            in runReplKind (indexFamilies indices) renamed q rmods scopes tbl mainMod
          ReplCheck -> do
            let cprog = checkDependent libPrefix indices (inferAllGlobals libPrefix tbl)
                _ = smSize (cpGlobals cprog)
            checkLegacyTypes allow libPrefix mods cprog
            if wAll then mapM_ ePutStrLn (checkPatternWarnings ((cpTables cprog),indexFamilies indices) mainMod rmods) else return ()
          ReplType label -> do
            let cprog = checkDependent libPrefix indices (inferAllGlobals libPrefix tbl)
            runReplType label mainMod cprog
          ReplInfo nm -> do
            let cprog = checkDependent libPrefix indices (inferAllGlobals libPrefix tbl)
            runReplInfo (dependentDisplay indices renamed) nm scopes (cpSurface cprog) mainMod
          ReplBrowse m -> do
            let cprog = checkDependent libPrefix indices (inferAllGlobals libPrefix tbl)
            runReplBrowse (dependentDisplay indices renamed) m loadedMods expMap (cpSurface cprog) mainMod
          ReplEval -> do
            let cprog0 = checkDependent libPrefix indices (inferAllGlobals libPrefix tbl)
            checkLegacyTypes allow libPrefix mods cprog0
            if wAll then mapM_ ePutStrLn (checkPatternWarnings ((cpTables cprog0),indexFamilies indices) mainMod rmods) else return ()
            let (cprog1, kindStr) = prepareReplEval rReg mainMod cprog0
                (fprog,memo) = specializeProgramEntry fusion cprog1 (qualName mainMod "_fhsi_main_")
            let passes = passesFor safe
            mprog <- checkedPipeline fusion profile reassoc legacy budgets libPrefix indices cprog1 memo opts passes (lowerProgram fprog)
            binPath <- linkAndEmit flags target passes stack host windows fastHsDir rtDir lvl onlyLL mPool extras out mprog
            writeFile (strAppend binPath ".kind") kindStr
          ReplNone -> return ()

main :: IO ()
main = withRegion (3 * 1024 * 1024 * 1024) $ do
  args <- getArgs
  if versionRequested args
    then putStrLn (strAppend "fhs " fastHsVersion)
    else case args of
      "design" : rest -> runDesign rest
      _ -> runCompiler args

-- As for the verifier, pass the arguments as separate strings. The design
-- client calls this exact executable for type checking and ordinary builds.
runDesign :: [Str] -> IO ()
runDesign args = do
  host <- IO primHostPlatform
  exe <- IO (\w -> primArgAt 0 w)
  let windows = host == 2
      python = if windows then "python" else "python3"
      path = hostPath windows exe
      adjacent = pathJoin (takeDir (takeDir path)) "tools/fhs_design.py"
  dir <- discoverFastHsDir windows
  when (strIndexOf '/' path < 0 && strEq dir ".") $
    die "Set FASTHS_DIR to the FastHs installation to use design from PATH"
  installed <- if strIndexOf '/' path < 0 then return False else fileExists adjacent
  let driver = if installed then adjacent else pathJoin dir "tools/fhs_design.py"
  rc <- system ([python, "-I", "-B", driver, path] ++ args)
  when (rc /= 0) $ exitWith rc

resourceOptions :: [Str]
resourceOptions = ["--resource-entry","--resource-contract","--max-memory","--max-static",
                   "--max-stack","--max-region","--max-region-depth","--max-call-depth"]

resourceFlag :: Str -> Bool
resourceFlag a = elemStr a ["--resources","--bounded","--no-alloc","--no-blocking"] ||
                 any (\key -> strStartsWith (strAppend key "=") a) resourceOptions

-- Preserve -o's operand even when it looks like a verification flag.
verifyOptions :: [Str] -> ([Str], [Str])
verifyOptions [] = ([], [])
verifyOptions (a:p:rest) | strEq a "-o" =
  let (vs,args) = verifyOptions rest in (vs,a:p:args)
verifyOptions (a:p:rest) | strEq a "--entry" || strEq a "--contract" || elemStr a resourceOptions =
  let (vs,args) = verifyOptions rest in (strConcat [a,"=",p]:vs,args)
verifyOptions (a:rest) =
  let (vs,args) = verifyOptions rest
  in if resourceFlag a || elemStr a ["--verify-only","--json","--require-contracts","--no-list-fusion","--reassociate-fp","--allow-io","--legacy-regions"] ||
        strStartsWith "--contract=" a || strStartsWith "--entry=" a || strStartsWith "--z3-timeout-ms=" a
     then (a:vs,args)
     else (vs,a:args)

runCompiler :: [Str] -> IO ()
runCompiler argv = do
  -- Batch runners for the pre-transition corpus pass this exact flag pair
  -- to each build. Never interpret arbitrary environment text as options.
  compatibility <- getEnv "FASTHS_COMPAT_FLAGS"
  let batch = case compatibility of
        Just "--allow-io --legacy-regions" -> True
        Just s | not (strNull s) -> die "invalid FASTHS_COMPAT_FLAGS"
        _ -> False
      (incremental,raw) = case argv of
        first:rest | strEq first "verify" -> (False,"--verify-only":rest)
        first:rest | strEq first "--incremental" -> (True,rest)
        _ -> (False,argv)
      files = filter (strStartsWith "--profile-use=") raw
      profile = case files of
        [] -> Nothing
        [opt] | strLen opt > 14 -> Just (strDrop 14 opt)
        _ -> die "expected one --profile-use=FILE"
      (controls,args) = verifyOptions (filter (\s -> not (strStartsWith "--profile-use=" s)) raw)
      fusion = not (elemStr "--no-list-fusion" controls)
      tuning = Tuning fusion (elemStr "--reassociate-fp" controls)
                      (batch || elemStr "--allow-io" controls) (batch || elemStr "--legacy-regions" controls) profile
      flags = filter (\arg -> not (elemStr arg ["--no-list-fusion","--reassociate-fp","--allow-io","--legacy-regions"])) controls
      closed a = resourceFlag a && not (strStartsWith "--max-stack=" a || strStartsWith "--max-call-depth=" a)
      options = if any closed flags then "--safe":args else args
      opts@(Opts _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ selfTest _ _ _ tgt safe) = parseArgs options defaultOpts
  when (not (null files) && (incremental || selfTest)) $ die "profile requires a single compilation"
  when (elemStr "--allow-io" controls) $ ePutStrLn "warning: IO is deprecated. Migrate to explicit Effect rows."
  when (selfTest && not (null flags)) $ die "cannot verify a self-test"
  when (safe && selfTest) $ die "--safe requires ordinary compilation"
  if selfTest
    then selfTestMirCheck
    else case tgt of
      Nothing     -> die usage
      Just target -> compilePipeline tuning flags incremental opts target
