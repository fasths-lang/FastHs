module Main where
import Fhs.Util (die, strStartsWith, strEndsWith, strTake, strDrop, strIndexOf, parseIntStr, takeDir, pathJoin, strJoin)
import Fhs.Version (fastHsVersion, versionRequested)
import Foreign.Ptr (Ptr, ptrToAddr)
import Foreign.C.Types (CChar, CInt)
import Foreign.Marshal.Alloc (allocaBytes)

-- =========================================================================
-- FastHs Interactive (fhsi) — GHCi-style Native Interactive Shell
-- =========================================================================

primHostPlatform :: World -> Int
primHostPlatform = _primitive "fast.hostPlatform"

foreign import ccall "fhsi_term_init" cTermInit :: IO ()
foreign import ccall "fhsi_term_is_tty" cTermIsTty :: IO CInt
foreign import ccall "fhsi_term_readline" cTermReadline :: Ptr CChar -> CInt -> Ptr CChar -> CInt -> IO CInt
foreign import ccall "fhsi_term_add_history" cTermAddHistory :: Ptr CChar -> CInt -> IO ()
foreign import ccall "fhsi_term_save_history" cTermSaveHistory :: IO ()
foreign import ccall "fhsi_term_clear_search_dirs" cTermClearSearchDirs :: IO ()
foreign import ccall "fhsi_term_add_search_dir" cTermAddSearchDir :: Ptr CChar -> CInt -> IO ()
foreign import ccall "fhsi_term_clear_session_syms" cTermClearSessionSyms :: IO ()
foreign import ccall "fhsi_term_add_session_sym" cTermAddSessionSym :: Ptr CChar -> CInt -> IO ()

getArg0 :: IO Str
getArg0 = IO (\w -> if primArgCount w > 0 then primArgAt 0 w else "fhsi")

flushStdout :: IO ()
flushStdout = IO (\w -> primHFlush 1 w)

readStdinLine :: IO (Maybe Str)
readStdinLine = IO (\w ->
  let s = primHGetLine 0 w
  in if strLen s < 0 then Nothing else Just s)

data ReadLineRes
  = RlLine Str
  | RlCancel
  | RlEof

withStrBytes :: Str -> (Ptr CChar -> CInt -> IO a) -> IO a
withStrBytes s k = do
  let n = strLen s
  allocaBytes (if n <= 0 then 8 else n) $ \p -> do
    let base = ptrToAddr p
        go i = if i >= n then return ()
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

readPromptLine :: Bool -> Str -> IO ReadLineRes
readPromptLine useTty prompt =
  if useTty then
    withStrBytes prompt $ \pPtr pLen ->
      allocaBytes 4096 $ \outBuf -> do
        rc <- cTermReadline pPtr pLen outBuf 4096
        let n = fromIntegral rc :: Int
        if n == (-1) then return RlEof
        else if n == (-2) then return RlCancel
        else do
          s <- peekStrBytes outBuf n
          return (RlLine s)
  else do
    putStr prompt
    flushStdout
    ml <- readStdinLine
    case ml of
      Nothing -> return RlEof
      Just l  -> return (RlLine l)

recordHistory :: Bool -> Str -> IO ()
recordHistory useTty s =
  when (useTty && not (strNull (trim s))) $ do
    withStrBytes s (\p n -> cTermAddHistory p n)
    cTermSaveHistory

-- =========================================================================
-- String & Lexical Utilities
-- =========================================================================

trim :: Str -> Str
trim s =
  let n = strLen s
      skipL i = if i < n && isSpace (strAt s i) then skipL (i + 1) else i
      skipR i = if i > 0 && isSpace (strAt s (i - 1)) then skipR (i - 1) else i
      a = skipL 0
      b = skipR n
  in if a >= b then "" else strSlice s a (b - a)

isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c == '_' || c == '\''

startsWithKw :: Str -> Str -> Bool
startsWithKw kw s =
  if not (strStartsWith kw s) then False
  else
    let klen = strLen kw
        slen = strLen s
    in slen == klen || not (isIdentChar (strAt s klen))

splitFirstWord :: Str -> (Str, Str)
splitFirstWord s0 =
  let s = trim s0
      n = strLen s
      go i = if i < n && not (isSpace (strAt s i)) then go (i + 1) else i
      k = go 0
  in (strSlice s 0 k, trim (strDrop k s))

splitWords :: Str -> [Str]
splitWords s =
  let t = trim s
  in if strNull t then [] else words t

-- Strip leading and optional trailing double quotes (for :set prompt "...")
unquote :: Str -> Str
unquote s =
  let t = trim s
      n = strLen t
  in if n >= 2 && strAt t 0 == '"' && strAt t (n - 1) == '"'
     then strSlice t 1 (n - 2)
     else t

indentLines :: Int -> Str -> Str
indentLines spaces s =
  let pad = strFromChars (replicate spaces ' ')
      ls  = lines s
  in strJoin "\n" (map (\l -> if strNull (trim l) then "" else strAppend pad l) ls)

countLeadSpaces :: Str -> Int
countLeadSpaces s =
  let n = strLen s
      go i = if i < n && strAt s i == ' ' then go (i + 1) else i
  in go 0

dedentBlock :: Str -> Str
dedentBlock s =
  let ls = lines s
      nonBlank = filter (\l -> not (strNull (trim l))) ls
      minInd = case nonBlank of
                 []     -> 0
                 (x:xs) -> foldl (\m l -> let k = countLeadSpaces l in if k < m then k else m) (countLeadSpaces x) xs
      dropSp l = if strNull (trim l) then "" else strDrop minInd l
  in strJoin "\n" (map dropSp ls)

-- Strip leading "let" keyword while preserving column alignment for multi-line blocks.
stripLetKeyword :: Str -> Str
stripLetKeyword s =
  let n = strLen s
      skipSp i = if i < n && (strAt s i == ' ' || strAt s i == '\t') then skipSp (i + 1) else i
      a = skipSp 0
  in if a + 3 <= n && strEq (strSlice s a 3) "let" then
       let pad = strFromChars (replicate (a + 3) ' ')
       in dedentBlock (strAppend pad (strDrop (a + 3) s))
     else dedentBlock s

-- Check whether an input starting with `let` has a matching top-level `in`
-- (distinguishing `let x = 1 in x + 2` [expression] from `let x = 1` [binding]).
hasOuterLetIn :: Str -> Bool
hasOuterLetIn s =
  let n = strLen s
      skipStr i =
        if i >= n then n
        else if strAt s i == '\\' then skipStr (i + 2)
        else if strAt s i == '"' then i + 1
        else skipStr (i + 1)
      skipLineComment i =
        if i >= n || strAt s i == '\n' then i else skipLineComment (i + 1)
      skipBlockComment i d =
        if i + 1 >= n then n
        else if strAt s i == '{' && strAt s (i + 1) == '-' then skipBlockComment (i + 2) (d + 1)
        else if strAt s i == '-' && strAt s (i + 1) == '}' then
          if d <= 1 then i + 2 else skipBlockComment (i + 2) (d - 1)
        else skipBlockComment (i + 1) d
      scanWord i = if i < n && isIdentChar (strAt s i) then scanWord (i + 1) else i
      go i pDepth letDepth =
        if i >= n then False
        else
          let c = strAt s i
          in if c == '"' then go (skipStr (i + 1)) pDepth letDepth
             else if c == '-' && i + 1 < n && strAt s (i + 1) == '-' then
               go (skipLineComment (i + 2)) pDepth letDepth
             else if c == '{' && i + 1 < n && strAt s (i + 1) == '-' then
               go (skipBlockComment (i + 2) 1) pDepth letDepth
             else if c == '\'' && i + 2 < n && (strAt s (i + 2) == '\'' || strAt s (i + 1) == '\\') then
               let nextI = if strAt s (i + 1) == '\\' then i + 4 else i + 3
               in go nextI pDepth letDepth
             else if c == '(' || c == '[' || c == '{' then
               go (i + 1) (pDepth + 1) letDepth
             else if c == ')' || c == ']' || c == '}' then
               go (i + 1) (if pDepth > 0 then pDepth - 1 else 0) letDepth
             else if pDepth == 0 && (isAlpha c || c == '_') then
               let j = scanWord i
                   w = strSlice s i (j - i)
               in if strEq w "let" then go j pDepth (letDepth + 1)
                  else if strEq w "in" then
                    if letDepth <= 1 then True
                    else go j pDepth (letDepth - 1)
                  else go j pDepth letDepth
             else go (i + 1) pDepth letDepth
  in go 0 0 0

-- Check if a single/multi-line input contains a top-level definition `=` (not ==, /=, <=, >=, =>).
hasTopLevelEq :: Str -> Bool
hasTopLevelEq s =
  let n = strLen s
      skipStr i =
        if i >= n then n
        else if strAt s i == '\\' then skipStr (i + 2)
        else if strAt s i == '"' then i + 1
        else skipStr (i + 1)
      skipLineComment i =
        if i >= n || strAt s i == '\n' then i else skipLineComment (i + 1)
      isOpChar c = elem c ['=', '!', '#', '$', '%', '&', '*', '+', '.', '/', '<', '>', '?', '@', '\\', '^', '|', '-', '~', ':']
      go i pDepth =
        if i >= n then False
        else
          let c = strAt s i
          in if c == '"' then go (skipStr (i + 1)) pDepth
             else if c == '-' && i + 1 < n && strAt s (i + 1) == '-' then
               go (skipLineComment (i + 2)) pDepth
             else if c == '(' || c == '[' || c == '{' then
               go (i + 1) (pDepth + 1)
             else if c == ')' || c == ']' || c == '}' then
               go (i + 1) (if pDepth > 0 then pDepth - 1 else 0)
             else if pDepth == 0 && c == '=' then
               let prevOp = i > 0 && isOpChar (strAt s (i - 1))
                   nextOp = i + 1 < n && isOpChar (strAt s (i + 1))
               in if not prevOp && not nextOp then True
                  else go (i + 1) pDepth
             else go (i + 1) pDepth
  in go 0 0

-- Classify user input into TopDecl, Import, LetBinding, or Expr.
data InputKind
  = InImport
  | InTopDecl
  | InLetBind Str    -- cleaned binding block
  | InExpr

classifyInput :: Str -> InputKind
classifyInput raw =
  let t = trim raw
  in if startsWithKw "import" t then InImport
     else if startsWithKw "data" t || startsWithKw "newtype" t || startsWithKw "type" t ||
             startsWithKw "class" t || startsWithKw "instance" t || startsWithKw "default" t ||
             startsWithKw "infix" t || startsWithKw "infixl" t || startsWithKw "infixr" t ||
             startsWithKw "foreign" t then InTopDecl
     else if startsWithKw "let" t then
       if hasOuterLetIn t then InExpr
       else InLetBind (stripLetKeyword raw)
     else if startsWithKw "if" t || startsWithKw "case" t || startsWithKw "do" t ||
             strStartsWith "\\" t || strStartsWith "(" t || strStartsWith "[" t ||
             strStartsWith "\"" t || strStartsWith "'" t then InExpr
     else if hasTopLevelEq t then InLetBind (dedentBlock raw)
     else InExpr

-- Extract declared module name from a .hs/.lhs file (defaults to "Main").
extractModuleName :: Str -> IO Str
extractModuleName path = do
  ex <- fileExists path
  if not ex then return "Main"
  else do
    src <- readFile path
    let ls = lines src
        scan [] = "Main"
        scan (l0:rest) =
          let l = trim l0
              l1 = if strStartsWith ">" l then trim (strDrop 1 l) else l
          in if strNull l1 || strStartsWith "--" l1 || strStartsWith "{-" l1 || strStartsWith "#" l1
             then scan rest
             else if startsWithKw "module" l1 then
               let (_, after) = splitFirstWord l1
                   (mn, _) = splitFirstWord after
                   -- strip trailing '(' if `module Foo(a,b)`
                   pIdx = strIndexOf '(' mn
               in if pIdx >= 0 then strTake pIdx mn else mn
             else "Main"
    return (scan ls)

-- Extract a short label for `:show bindings`.
bindingLabel :: Str -> Str
bindingLabel blk =
  let ls = filter (\l -> not (strNull (trim l))) (lines blk)
  in case ls of
       []    -> "_"
       (l:_) -> let s = trim l
                in if strLen s > 60 then strAppend (strTake 57 s) "..." else s

-- =========================================================================
-- REPL Session State
-- =========================================================================

-- ReplState host useTty fhsBin fastHsDir tmpDir incDirs loads imports topDecls lets optLevel warnAll regionCap customPrompt quiet
data ReplState = ReplState Int Bool Str (Maybe Str) Str [Str] [(Str, Str)] [Str] [Str] [(Str, Str)] Int Bool Int Str Bool

rsHost :: ReplState -> Int
rsHost (ReplState h _ _ _ _ _ _ _ _ _ _ _ _ _ _) = h

rsUseTty :: ReplState -> Bool
rsUseTty (ReplState _ u _ _ _ _ _ _ _ _ _ _ _ _ _) = u

rsFhsBin :: ReplState -> Str
rsFhsBin (ReplState _ _ f _ _ _ _ _ _ _ _ _ _ _ _) = f

rsFastHsDir :: ReplState -> Maybe Str
rsFastHsDir (ReplState _ _ _ d _ _ _ _ _ _ _ _ _ _ _) = d

rsTmpDir :: ReplState -> Str
rsTmpDir (ReplState _ _ _ _ t _ _ _ _ _ _ _ _ _ _) = t

rsIncDirs :: ReplState -> [Str]
rsIncDirs (ReplState _ _ _ _ _ i _ _ _ _ _ _ _ _ _) = i

rsLoads :: ReplState -> [(Str, Str)]
rsLoads (ReplState _ _ _ _ _ _ l _ _ _ _ _ _ _ _) = l

rsImports :: ReplState -> [Str]
rsImports (ReplState _ _ _ _ _ _ _ im _ _ _ _ _ _ _) = im

rsTopDecls :: ReplState -> [Str]
rsTopDecls (ReplState _ _ _ _ _ _ _ _ td _ _ _ _ _ _) = td

rsLets :: ReplState -> [(Str, Str)]
rsLets (ReplState _ _ _ _ _ _ _ _ _ ls _ _ _ _ _) = ls

rsOptLevel :: ReplState -> Int
rsOptLevel (ReplState _ _ _ _ _ _ _ _ _ _ o _ _ _ _) = o

rsWarnAll :: ReplState -> Bool
rsWarnAll (ReplState _ _ _ _ _ _ _ _ _ _ _ w _ _ _) = w

rsRegionCap :: ReplState -> Int
rsRegionCap (ReplState _ _ _ _ _ _ _ _ _ _ _ _ r _ _) = r

rsCustomPrompt :: ReplState -> Str
rsCustomPrompt (ReplState _ _ _ _ _ _ _ _ _ _ _ _ _ p _) = p

rsQuiet :: ReplState -> Bool
rsQuiet (ReplState _ _ _ _ _ _ _ _ _ _ _ _ _ _ q) = q

setLoads :: [(Str, Str)] -> ReplState -> ReplState
setLoads l (ReplState h u f d t i _ im td ls o w r p q) = ReplState h u f d t i l im td ls o w r p q

setImports :: [Str] -> ReplState -> ReplState
setImports im (ReplState h u f d t i l _ td ls o w r p q) = ReplState h u f d t i l im td ls o w r p q

setTopDecls :: [Str] -> ReplState -> ReplState
setTopDecls td (ReplState h u f d t i l im _ ls o w r p q) = ReplState h u f d t i l im td ls o w r p q

setLets :: [(Str, Str)] -> ReplState -> ReplState
setLets ls (ReplState h u f d t i l im td _ o w r p q) = ReplState h u f d t i l im td ls o w r p q

setOptLevel :: Int -> ReplState -> ReplState
setOptLevel o (ReplState h u f d t i l im td ls _ w r p q) = ReplState h u f d t i l im td ls o w r p q

setWarnAll :: Bool -> ReplState -> ReplState
setWarnAll w (ReplState h u f d t i l im td ls o _ r p q) = ReplState h u f d t i l im td ls o w r p q

setRegionCap :: Int -> ReplState -> ReplState
setRegionCap r (ReplState h u f d t i l im td ls o w _ p q) = ReplState h u f d t i l im td ls o w r p q

setPrompt :: Str -> ReplState -> ReplState
setPrompt p (ReplState h u f d t i l im td ls o w r _ q) = ReplState h u f d t i l im td ls o w r p q

setIncDirs :: [Str] -> ReplState -> ReplState
setIncDirs i (ReplState h u f d t _ l im td ls o w r p q) = ReplState h u f d t i l im td ls o w r p q

-- =========================================================================
-- Session File Synthesis & Compiler Invocation
-- =========================================================================

sessFilePath :: ReplState -> Str
sessFilePath st = pathJoin (rsTmpDir st) "_fhsi_session.hs"

runBinPath :: ReplState -> Str
runBinPath st =
  let base = pathJoin (rsTmpDir st) "_fhsi_run"
  in if rsHost st == 2 then strAppend base ".exe" else base

-- If a single-line binding is a non-function value binding `pat = rhs`
-- (e.g. `x = x + 5` or `(a, b) = (1, 2)`), return `Just (pat, rhs)` so we can
-- emit two-step non-recursive shadowing: `let _fhsi_vN = rhs in let pat = _fhsi_vN`.
splitSimpleValBind :: Str -> Maybe (Str, Str)
splitSimpleValBind blk =
  if strIndexOf '\n' (trim blk) >= 0 then Nothing
  else
    let s = trim blk
        n = strLen s
        isOpChar c = elem c ['=', '!', '#', '$', '%', '&', '*', '+', '.', '/', '<', '>', '?', '@', '\\', '^', '|', '-', '~', ':']
        findEq i d =
          if i >= n then -1
          else
            let c = strAt s i
            in if c == '(' || c == '[' || c == '{' then findEq (i + 1) (d + 1)
               else if c == ')' || c == ']' || c == '}' then findEq (i + 1) (if d > 0 then d - 1 else 0)
               else if d == 0 && c == '=' then
                 let prevOp = i > 0 && isOpChar (strAt s (i - 1))
                     nextOp = i + 1 < n && isOpChar (strAt s (i + 1))
                 in if not prevOp && not nextOp then i else findEq (i + 1) d
               else findEq (i + 1) d
        eqIdx = findEq 0 0
    in if eqIdx <= 0 then Nothing
       else
         let lhs = trim (strTake eqIdx s)
             rhs = trim (strDrop (eqIdx + 1) s)
             -- Simple LHS: single identifier OR parenthesized/bracketed pattern (no top-level spaces)
             hasTopSpace =
               let go i d =
                     if i >= strLen lhs then False
                     else let c = strAt lhs i
                          in if c == '(' || c == '[' then go (i + 1) (d + 1)
                             else if c == ')' || c == ']' then go (i + 1) (if d > 0 then d - 1 else 0)
                             else if d == 0 && isSpace c then True
                             else go (i + 1) d
               in go 0 0
         in if not hasTopSpace && not (strNull rhs) && not (strStartsWith "\\" rhs) && strIndexOf ';' rhs < 0
            then Just (lhs, rhs)
            else Nothing

-- Render a session binding step; uses two-step temp binding for `it` and simple value bindings
-- so shadowing (`x = x + 5`, `it = it * 10`) refers to the outer binding rather than self-recursing.
renderLetStep :: Int -> (Str, Str) -> Str -> Str
renderLetStep idx (lbl, blk) body =
  if strEq lbl "it" then
    let tmp = strConcat ["_fhsi_it_", showInt idx, "_"]
    in strConcat ["  let\n    ", tmp, " = (\n", indentLines 6 blk, "\n    )\n  in\n  let\n    it = ", tmp, "\n  in\n", body]
  else
    case splitSimpleValBind blk of
      Just (lhs, rhs) ->
        let tmp = strConcat ["_fhsi_v_", showInt idx, "_"]
        in strConcat ["  let\n    ", tmp, " = (\n", indentLines 6 rhs, "\n    )\n  in\n  let\n    ", lhs, " = ", tmp, "\n  in\n", body]
      Nothing ->
        strConcat ["  let\n", indentLines 4 blk, "\n  in\n", body]

renderSession :: ReplState -> Maybe Str -> Str
renderSession st mExpr =
  let header = "module FhsiSession where\n"
      imps = if null (rsImports st) then "" else strAppend (strJoin "\n" (rsImports st)) "\n"
      tds  = if null (rsTopDecls st) then "" else strAppend (strJoin "\n" (rsTopDecls st)) "\n"
      wrapLets _ [] body = body
      wrapLets k (b : rest) body = renderLetStep k b (wrapLets (k + 1) rest body)
      exprDef =
        case mExpr of
          Nothing ->
            if null (rsLets st) then ""
            else strConcat ["_fhsi_check_ :: ()\n_fhsi_check_ =\n", wrapLets 0 (rsLets st) "  ()\n"]
          Just e ->
            strConcat ["_fhsi_expr_ =\n", wrapLets 0 (rsLets st) (strConcat ["  (\n", indentLines 4 e, "\n  )\n"])]
  in strConcat [header, imps, tds, exprDef]

runFhs :: ReplState -> [Str] -> IO Int
runFhs st extraArgs = do
  let incArgs  = map (\d -> strAppend "-i" d) (rsIncDirs st)
      loadArgs = map (\(p, _) -> strAppend "--repl-load=" p) (rsLoads st)
      warnArgs = if rsWarnAll st then ["-Wall"] else []
      optArg   = strAppend "-O" (showInt (rsOptLevel st))
      regArg   = strAppend "--repl-region=" (showInt (rsRegionCap st))
      fhsArgs  = [optArg, regArg] ++ warnArgs ++ incArgs ++ loadArgs ++ extraArgs
  if rsHost st == 0 then
    -- Ensure generous stack on Linux so fhsi works out of the box under default ulimit -s 8192.
    let envPrefix =
          case rsFastHsDir st of
            Just d  -> strConcat ["FASTHS_DIR='", d, "' "]
            Nothing -> ""
        shCmd = strConcat ["ulimit -s unlimited 2>/dev/null || true; ", envPrefix, "exec \"$@\""]
    in system (["/bin/sh", "-c", shCmd, "fhsi", rsFhsBin st] ++ fhsArgs)
  else if rsHost st == 1 then
    case rsFastHsDir st of
      Just d  -> system (["/usr/bin/env", strAppend "FASTHS_DIR=" d, rsFhsBin st] ++ fhsArgs)
      Nothing -> system (rsFhsBin st : fhsArgs)
  else
    system (rsFhsBin st : fhsArgs)

checkSession :: ReplState -> IO Bool
checkSession st = do
  let sp = sessFilePath st
  writeFile sp (renderSession st Nothing)
  rc <- runFhs st ["--repl-check", sp]
  return (rc == 0)

evalExpression :: ReplState -> Str -> IO ReplState
evalExpression st rawExpr = do
  let sp = sessFilePath st
      bp = runBinPath st
  writeFile sp (renderSession st (Just rawExpr))
  rc <- runFhs st ["--repl-eval", sp, "-o", bp]
  if rc /= 0 then return st
  else do
    runRc <- system [bp]
    if runRc /= 0 then return st
    else do
      let kp = strAppend bp ".kind"
      hasKind <- fileExists kp
      if not hasKind then return st
      else do
        k <- readFile kp
        if strEq (trim k) "pure" then
          return (setLets (rsLets st ++ [("it", rawExpr)]) st)
        else return st

-- =========================================================================
-- REPL Prompt & Commands
-- =========================================================================

formatPrompt :: ReplState -> Str
formatPrompt st =
  if not (strNull (rsCustomPrompt st)) then rsCustomPrompt st
  else if null (rsLoads st) then "fhsi> "
  else strConcat ["fhsi[", strJoin "," (map snd (rsLoads st)), "]> "]

helpText :: Str
helpText = strJoin "\n"
  [ "FastHs Interactive (fhsi) commands:"
  , "  <expr>                  Evaluate expression (binds `it`) or execute IO action"
  , "  let <pat> = <expr>      Bind a variable or function in the current session"
  , "  <decl>                  Define data/newtype/type/class/instance/function"
  , "  import [qualified] M    Import a module into the session"
  , "  :{ ... :}               Enter a multi-line expression or declaration block"
  , "  :type, :t <expr>        Show the inferred type of an expression"
  , "  :kind, :k <type>        Show the kind of a type or type class"
  , "  :info, :i <name>        Show detailed info (definition, instances, fixity)"
  , "  :browse, :b [Mod]       List types and signatures exported by a module"
  , "  :load, :l <file...>     Load Haskell source file(s) into the session"
  , "  :reload, :r             Reload currently loaded file(s) from disk"
  , "  :module, :m [+|-] M...  Add (+M), remove (-M), or replace module imports"
  , "  :show <what>            Show bindings | imports | modules | options"
  , "  :set <opt>              Set -O0|-O1|-O2, -Wall|-Wno-all, +region <MB>, prompt \"...\""
  , "  :clear, :reset          Clear all session bindings, declarations, and imports"
  , "  :! <cmd>                Run an external shell command"
  , "  :help, :h, :?           Show this help message"
  , "  :quit, :q               Exit fhsi"
  , ""
  , "Line editing (native TTY on Linux, macOS, and Windows):"
  , "  Tab                     Complete commands, modules, file paths, and bindings"
  , "  Up / Down, Ctrl+P / N   Navigate persistent command history"
  , "  Ctrl+R                  Incremental reverse history search"
  , "  Left / Right, Ctrl+←/→  Move by character or word (Home/End, Ctrl+A/E/U/K/W/L)"
  ]

readMultiLine :: Bool -> [Str] -> IO (Maybe Str)
readMultiLine useTty acc = do
  res <- readPromptLine useTty "fhsi| "
  case res of
    RlEof    -> return (Just (strJoin "\n" (reverse acc)))
    RlCancel -> return Nothing
    RlLine l -> do
      recordHistory useTty l
      if strEq (trim l) ":}" then return (Just (strJoin "\n" (reverse acc)))
      else readMultiLine useTty (l : acc)

handleShow :: ReplState -> Str -> IO ReplState
handleShow st arg = do
  let what = trim arg
  if strEq what "bindings" || strNull what then
    let nonIt = filter (\(lbl, _) -> not (strEq lbl "it")) (rsLets st)
        hasIt = any (\(lbl, _) -> strEq lbl "it") (rsLets st)
    in if null nonIt && not hasIt then putStrLn "(no session bindings)"
       else do
         mapM_ (\(lbl, _) -> putStrLn (strAppend "  " lbl)) nonIt
         when hasIt $ putStrLn "  it"
  else if strEq what "imports" then
    if null (rsImports st) then putStrLn "  import FastPrelude (implicit)"
    else mapM_ (\im -> putStrLn (strAppend "  " im)) (rsImports st)
  else if strEq what "modules" then
    if null (rsLoads st) then putStrLn "(no files loaded)"
    else mapM_ (\(p, m) -> putStrLn (strConcat ["  ", m, " (", p, ")"])) (rsLoads st)
  else if strEq what "options" then do
    putStrLn (strConcat ["  optimization : -O", showInt (rsOptLevel st)])
    putStrLn (strConcat ["  warnings     : ", if rsWarnAll st then "-Wall" else "-Wno-all"])
    putStrLn (strConcat ["  region cap   : ", showInt (rsRegionCap st `quot` 1048576), " MiB"])
    putStrLn (strConcat ["  compiler     : ", rsFhsBin st])
  else putStrLn "usage: :show bindings | imports | modules | options"
  return st

handleSet :: ReplState -> Str -> IO ReplState
handleSet st arg = do
  let (k, v) = splitFirstWord arg
  if strEq k "-O0" then return (setOptLevel 0 st)
  else if strEq k "-O1" then return (setOptLevel 1 st)
  else if strEq k "-O2" then return (setOptLevel 2 st)
  else if strEq k "-Wall" then return (setWarnAll True st)
  else if strEq k "-Wno-all" then return (setWarnAll False st)
  else if strEq k "prompt" then return (setPrompt (unquote v) st)
  else if strEq k "+region" then
    case parseIntStr v of
      Just mb | mb > 0 -> return (setRegionCap (mb * 1048576) st)
      _ -> do { putStrLn "usage: :set +region <MiB>"; return st }
  else if strStartsWith "-i" k then
    let d = strDrop 2 k
    in if strNull d then return st else return (setIncDirs (rsIncDirs st ++ [d]) st)
  else if strNull k then handleShow st "options"
  else do
    putStrLn (strAppend "unknown :set option: " arg)
    return st

normWinPath :: Int -> Str -> Str
normWinPath host p =
  if host == 2 && strIndexOf '\\' p >= 0
  then strFromChars (map (\c -> if c == '\\' then '/' else c) (strToChars p))
  else p

handleLoad :: ReplState -> [Str] -> IO ReplState
handleLoad st [] = do
  let st1 = setLoads [] st
  putStrLn "Unloaded all modules."
  return st1
handleLoad st files = do
  let resolveOne [] acc = return (reverse acc)
      resolveOne (f0:fs) acc = do
        let f = normWinPath (rsHost st) f0
        mn <- extractModuleName f
        resolveOne fs ((f, mn) : acc)
  pairs <- resolveOne files []
  let st1 = setLoads pairs (setLets [] (setTopDecls [] st))
  ok <- checkSession st1
  if ok then do
    putStrLn (strConcat ["Loaded: ", strJoin ", " (map (\(p, m) -> strConcat [m, " (", p, ")"]) pairs)])
    return st1
  else do
    putStrLn "Failed, previous session preserved."
    return st

handleModule :: ReplState -> Str -> IO ReplState
handleModule st arg = do
  let ws = splitWords arg
  case ws of
    [] -> do
      let st1 = setImports [] st
      return st1
    (first : rest) ->
      if strStartsWith "+" first then
        let mods = (let d = strDrop 1 first in if strNull d then rest else d : rest)
            newImps = map (\m -> strAppend "import " m) mods
            st1 = setImports (rsImports st ++ newImps) st
        in do
          ok <- checkSession st1
          if ok then return st1 else return st
      else if strStartsWith "-" first then
        let mods = (let d = strDrop 1 first in if strNull d then rest else d : rest)
            keep im = not (any (\m -> strEq (trim im) (strAppend "import " m)) mods)
        in return (setImports (filter keep (rsImports st)) st)
      else
        let newImps = map (\m -> strAppend "import " m) (first : rest)
            st1 = setImports newImps st
        in do
          ok <- checkSession st1
          if ok then return st1 else return st

handleColonCmd :: ReplState -> Str -> IO (Bool, ReplState)
handleColonCmd st line = do
  let (cmd, rest) = splitFirstWord line
  if strEq cmd ":q" || strEq cmd ":quit" || strEq cmd ":exit" then
    return (False, st)
  else if strEq cmd ":h" || strEq cmd ":help" || strEq cmd ":?" then do
    putStrLn helpText
    return (True, st)
  else if strEq cmd ":t" || strEq cmd ":type" then do
    if strNull rest then putStrLn "usage: :type <expr>"
    else do
      let sp = sessFilePath st
      writeFile sp (renderSession st (Just rest))
      _ <- runFhs st [strAppend "--repl-type=" rest, sp]
      return ()
    return (True, st)
  else if strEq cmd ":k" || strEq cmd ":kind" then do
    if strNull rest then putStrLn "usage: :kind <type>"
    else do
      let sp = sessFilePath st
      writeFile sp (renderSession st Nothing)
      _ <- runFhs st [strAppend "--repl-kind=" rest, sp]
      return ()
    return (True, st)
  else if strEq cmd ":i" || strEq cmd ":info" then do
    if strNull rest then putStrLn "usage: :info <name>"
    else do
      let sp = sessFilePath st
      writeFile sp (renderSession st Nothing)
      _ <- runFhs st [strAppend "--repl-info=" rest, sp]
      return ()
    return (True, st)
  else if strEq cmd ":b" || strEq cmd ":browse" then do
    let sp = sessFilePath st
    writeFile sp (renderSession st Nothing)
    _ <- runFhs st [strAppend "--repl-browse=" rest, sp]
    return (True, st)
  else if strEq cmd ":l" || strEq cmd ":load" then do
    let rawPath = unquote rest
    isSingle <- if strNull rawPath then return False else fileExists rawPath
    let files = if isSingle then [rawPath] else splitWords rest
    st1 <- handleLoad st files
    return (True, st1)
  else if strEq cmd ":r" || strEq cmd ":reload" then
    if null (rsLoads st) then do
      putStrLn "No files loaded."
      return (True, st)
    else do
      ok <- checkSession st
      when ok $ putStrLn (strConcat ["Reloaded: ", strJoin ", " (map snd (rsLoads st))])
      return (True, st)
  else if strEq cmd ":m" || strEq cmd ":module" then do
    st1 <- handleModule st rest
    return (True, st1)
  else if strEq cmd ":show" then do
    st1 <- handleShow st rest
    return (True, st1)
  else if strEq cmd ":set" then do
    st1 <- handleSet st rest
    return (True, st1)
  else if strEq cmd ":unset" then do
    let st1 = if strEq rest "-Wall" then setWarnAll False st
              else if strEq rest "prompt" then setPrompt "" st
              else st
    return (True, st1)
  else if strEq cmd ":clear" || strEq cmd ":reset" then do
    putStrLn "Session cleared."
    return (True, setLoads [] (setImports [] (setTopDecls [] (setLets [] st))))
  else if strEq cmd ":!" then do
    if not (strNull rest) then do
      _ <- if rsHost st == 2 then system ["cmd", "/c", rest]
           else system ["/bin/sh", "-c", rest]
      return ()
    else return ()
    return (True, st)
  else if strEq cmd ":{" then do
    mBlk <- readMultiLine (rsUseTty st) []
    case mBlk of
      Nothing  -> return (True, st)
      Just blk -> do
        st1 <- processInput st blk
        return (True, st1)
  else do
    putStrLn (strConcat ["unknown command: ", cmd, " (use :help for a list of commands)"])
    return (True, st)

processInput :: ReplState -> Str -> IO ReplState
processInput st raw = do
  let t = trim raw
  if strNull t || strStartsWith "--" t then return st
  else if strStartsWith ":" t then do
    (_, st1) <- handleColonCmd st t
    return st1
  else
    case classifyInput raw of
      InImport -> do
        let st1 = setImports (rsImports st ++ [t]) st
        ok <- checkSession st1
        if ok then return st1 else return st
      InTopDecl -> do
        let st1 = setTopDecls (rsTopDecls st ++ [dedentBlock raw]) st
        ok <- checkSession st1
        if ok then return st1 else return st
      InLetBind blk -> do
        let lbl = bindingLabel blk
            st1 = setLets (rsLets st ++ [(lbl, blk)]) st
        ok <- checkSession st1
        if ok then return st1 else return st
      InExpr ->
        evalExpression st raw

extractDeclSym :: Str -> Maybe Str
extractDeclSym blk =
  let t = trim blk
      (w1, rest1) = splitFirstWord t
      isSymHead c = isAlpha c || c == '_'
      cleanWord w =
        let n = strLen w
            go i = if i < n && isIdentChar (strAt w i) then go (i + 1) else i
            k = go 0
        in if k > 0 && isSymHead (strAt w 0) then Just (strTake k w) else Nothing
  in if strEq w1 "data" || strEq w1 "newtype" || strEq w1 "type" || strEq w1 "class" then
       let (w2, _) = splitFirstWord rest1
       in cleanWord w2
     else cleanWord w1

syncCompletion :: ReplState -> IO ()
syncCompletion st =
  when (rsUseTty st) $ do
    cTermClearSearchDirs
    let libDir = case rsFastHsDir st of
                   Just d  -> pathJoin d "lib"
                   Nothing -> "lib"
        dirs = [libDir, "."] ++ rsIncDirs st ++ map (\(p, _) -> takeDir p) (rsLoads st)
    mapM_ (\d -> withStrBytes d (\p n -> cTermAddSearchDir p n)) dirs
    cTermClearSessionSyms
    let addSym s = withStrBytes s (\p n -> cTermAddSessionSym p n)
    mapM_ (\(_, blk) -> case extractDeclSym blk of { Just nm -> addSym nm; Nothing -> return () }) (rsLets st)
    mapM_ (\blk -> case extractDeclSym blk of { Just nm -> addSym nm; Nothing -> return () }) (rsTopDecls st)

replLoop :: ReplState -> IO ()
replLoop st = do
  syncCompletion st
  res <- readPromptLine (rsUseTty st) (formatPrompt st)
  case res of
    RlEof -> do
      when (not (rsQuiet st) && not (rsUseTty st)) $ putStrLn ""
      return ()
    RlCancel -> replLoop st
    RlLine line -> do
      recordHistory (rsUseTty st) line
      let t = trim line
      if strNull t || strStartsWith "--" t then replLoop st
      else if strStartsWith ":" t then do
        (cont, st1) <- handleColonCmd st t
        if cont then replLoop st1 else return ()
      else do
        st1 <- processInput st line
        replLoop st1

-- =========================================================================
-- CLI Parsing & Tool Discovery
-- =========================================================================

-- CliOpts: incDirs optLevel warnAll quiet evalExprs loadFiles
data CliOpts = CliOpts [Str] Int Bool Bool [Str] [Str]

parseCli :: [Str] -> CliOpts -> CliOpts
parseCli [] o = o
parseCli (a : rest) (CliOpts incs opt wAll q evals files) =
  if strEq a "-q" || strEq a "--quiet" then parseCli rest (CliOpts incs opt wAll True evals files)
  else if strEq a "-O0" then parseCli rest (CliOpts incs 0 wAll q evals files)
  else if strEq a "-O1" then parseCli rest (CliOpts incs 1 wAll q evals files)
  else if strEq a "-O2" then parseCli rest (CliOpts incs 2 wAll q evals files)
  else if strEq a "-Wall" then parseCli rest (CliOpts incs opt True q evals files)
  else if strEq a "-e" then
    case rest of
      (expr : rest2) -> parseCli rest2 (CliOpts incs opt wAll q (evals ++ [expr]) files)
      []             -> die "fhsi: missing argument after -e"
  else if strStartsWith "-i" a then
    let d = strDrop 2 a
    in parseCli rest (CliOpts (if strNull d then incs else incs ++ [d]) opt wAll q evals files)
  else if strEq a "-h" || strEq a "--help" then
    die "usage: fhsi [-q|--quiet] [-O0|-O1|-O2] [-Wall] [-iDIR]... [-e EXPR]... [FILE.hs]..."
  else if strStartsWith "-" a then
    die (strAppend "fhsi: unknown option: " a)
  else
    parseCli rest (CliOpts incs opt wAll q evals (files ++ [a]))

discoverPaths :: Int -> IO (Str, Maybe Str)
discoverPaths host = do
  let fhsName = if host == 2 then "fhs.exe" else "fhs"
      norm = normWinPath host
  mFhsEnv <- getEnv "FHS"
  mDirEnv <- getEnv "FASTHS_DIR"
  arg0 <- getArg0
  let binDir = takeDir (norm arg0)
      siblingFhs = pathJoin binDir fhsName
      parentDir = takeDir binDir
  hasSib <- fileExists siblingFhs
  hasParentLib <- fileExists (pathJoin parentDir "lib/FastPrelude.hs")
  hasCwdLib <- fileExists "lib/FastPrelude.hs"
  let resolvedDir =
        case mDirEnv of
          Just d  -> Just (norm d)
          Nothing -> if hasParentLib then Just parentDir
                     else if hasCwdLib then Just "."
                     else Nothing
  fhsBin <- case mFhsEnv of
              Just p -> return (norm p)
              Nothing ->
                if hasSib then return siblingFhs
                else case resolvedDir of
                       Just d -> do
                         let p = pathJoin (pathJoin d "bin") fhsName
                         ex <- fileExists p
                         if ex then return p else return fhsName
                       Nothing -> return fhsName
  return (fhsBin, resolvedDir)

discoverTmpDir :: Int -> IO Str
discoverTmpDir host = do
  mTmp <- if host == 2 then getEnv "TEMP" else getEnv "TMPDIR"
  case mTmp of
    Just d | not (strNull d) -> return (normWinPath host d)
    _ -> return (if host == 2 then "." else "/tmp")

main :: IO ()
main = withRegion (128 * 1024 * 1024) $ do
  args <- getArgs
  if versionRequested args
    then putStrLn (strAppend "fhsi " fastHsVersion)
    else runInteractive args

runInteractive :: [Str] -> IO ()
runInteractive args = do
  host <- IO primHostPlatform
  let CliOpts incs opt wAll quiet evals files = parseCli args (CliOpts [] 0 False False [] [])
  (fhsBin, fhsDir) <- discoverPaths host
  tmpDir <- discoverTmpDir host
  ttyFlag <- cTermIsTty
  let useTty = null evals && ttyFlag /= 0
  when useTty cTermInit
  let st0 = ReplState host useTty fhsBin fhsDir tmpDir incs [] [] [] [] opt wAll 268435456 "" quiet
  st1 <- if null files then return st0 else handleLoad st0 files
  if not (null evals) then do
    let runEvals st [] = return ()
        runEvals st (e:es) = do
          st' <- processInput st e
          runEvals st' es
    runEvals st1 evals
  else do
    when (not quiet) $ do
      putStrLn "FastHs Interactive (fhsi) — Strict Haskell 2010, no-malloc, no-GC, explicit regions"
      putStrLn "Type :help for available commands, :quit to exit."
    replLoop st1
    when useTty cTermSaveHistory
