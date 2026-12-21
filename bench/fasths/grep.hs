-- Byte-oriented grep. The benchmark passes the very same explicit files to
-- both programs, so directory walking and ignore rules are outside this CLI.
module Main where

import Data.ByteScan (mask32, trailingZeros, leadingZeros, population)
import qualified GrepRegex as RE
import System.FileView (parWindowSum, readFileView, readWindow)

data Options = Options
  { fixed, ignoreCase, wholeWord, wholeLine, invert :: Bool
  , numbered, countOnly, includeZero, listFiles, quiet :: Bool
  , filenames :: Maybe Bool
  , workers :: Int
  }

defaults :: Options
defaults = Options
  { fixed = False, ignoreCase = False, wholeWord = False, wholeLine = False
  , invert = False, numbered = False, countOnly = False, includeZero = False
  , listFiles = False, quiet = False, filenames = Nothing, workers = 1
  }

usage :: Str
usage = "fhgrep [-FivwxnclqHI] [--include-zero] [-j N] [--] PATTERN [FILE ...]\n\
        \  Byte regex: ^ $ . [] () | * + ? and \\d \\w \\s. See bench/grep.md for limits.\n\
        \  -F literal   -i ASCII ignore case   -v invert   -w word   -x line\n\
        \  -n numbers   -c line counts         -l paths    -q quiet  -H/-I path prefix\n\
        \  -j 1..64 workers for counts. Reads one file at a time or stdin (-)."

failWith :: Str -> IO a
failWith msg = do
  ePutStrLn (strAppend "fhgrep: " msg)
  exitWith 2

flags :: Options -> String -> IO Options
flags o [] = return o
flags o (c : cs) =
  case c of
    'F' -> flags (o { fixed = True }) cs
    'i' -> flags (o { ignoreCase = True }) cs
    'w' -> flags (o { wholeWord = True }) cs
    'x' -> flags (o { wholeLine = True }) cs
    'v' -> flags (o { invert = True }) cs
    'n' -> flags (o { numbered = True }) cs
    'c' -> flags (o { countOnly = True }) cs
    'l' -> flags (o { listFiles = True }) cs
    'q' -> flags (o { quiet = True }) cs
    'H' -> flags (o { filenames = Just True }) cs
    'I' -> flags (o { filenames = Just False }) cs
    _ -> failWith (strAppend "unknown option -" (strFromChars [c]))

parse :: Options -> [Str] -> IO (Options, Str, [Str])
parse o [] = failWith usage
parse o (arg : rest)
  | arg == "--help" || arg == "-h" = do
    putStrLn usage
    exitWith 0
  | arg == "--include-zero" = parse (o { includeZero = True }) rest
  | arg == "--" = case rest of
    [] -> failWith usage
    (pat : paths) -> return (o, pat, paths)
  | arg == "-j" = case rest of
    [] -> failWith usage
    (v : args) -> case readMaybe (strToChars v) of
      Just n | n >= 1 && n <= 64 -> parse (o { workers = n }) args
      _ -> failWith "expected -j 1..64"
  | strLen arg > 2 && strSlice arg 0 2 == "-j" =
    parse o ("-j" : strSlice arg 2 (strLen arg - 2) : rest)
  | strLen arg > 1 && strAt arg 0 == '-' = do
    opts <- flags o (tail (strToChars arg))
    parse opts rest
  | otherwise = return (o, arg, rest)

-- Work in complete vectors with a scalar tail. Zero masks skip 32 bytes
-- at a time, and a set bit directly gives the offset of a matching byte.
lineEnd :: Str -> Int -> Int
lineEnd s i
  | i <= strLen s - 32 =
    let hits = mask32 s i 10 255
    in if hits == 0 then lineEnd s (i + 32) else i + trailingZeros hits
  | i >= strLen s || strAt s i == '\n' = i
  | otherwise = lineEnd s (i + 1)

countLF :: Str -> Int -> Int -> Int -> Int
countLF s i end acc
  | i <= end - 128 =
    let block = strSlice s i 128
        n k = population (mask32 block k 10 255)
    in countLF s (i + 128) end (acc + n 0 + n 32 + n 64 + n 96)
  | i <= end - 32 = countLF s (i + 32) end (acc + population (mask32 s i 10 255))
  | i >= end = acc
  | otherwise = countLF s (i + 1) end (if strAt s i == '\n' then acc + 1 else acc)

lineStart :: Str -> Int -> Int
lineStart s i
  | i >= 32 =
    let hits = mask32 s (i - 32) 10 255
    in if hits == 0 then lineStart s (i - 32) else i + 32 - leadingZeros hits
  | i == 0 || strAt s (i - 1) == '\n' = i
  | otherwise = lineStart s (i - 1)

lower :: Char -> Char
lower c = if isUpper c then chr (ord c + 32) else c

-- Check a pair of bytes at 32 potential matches at once. Ignoring bit
-- five is just a filter. The scalar check still distinguishes '[' and '{'.
-- Both slices have the same length. After rejecting a short window the
-- unsigned loop guard proves the bounds for both mask32 loads.
candidate :: Str -> Int -> Int -> Int -> Int -> Int -> Int -> Int
candidate s i delta a b maskA maskB =
  let n = strLen s - delta
  in if i > n - 32 then i else
    let left = strSlice s 0 n
        right = strSlice s delta n
        go j =
          if ugtI j (n - 32) then j
          else
            let hits = andI (mask32 left j a maskA) (mask32 right j b maskB)
            in if hits == 0 then go (j + 32) else j + trailingZeros hits
    in go i

data Literal = Literal Str Int Int Int Bool Bool

literal :: Options -> Str -> Literal
literal o pat =
  let n = strLen pat
      -- Uppercase letters in mixed-case text are typically more selective
      -- than a lowercase final byte. Either offset is a necessary test.
      choose k
        | k >= n - 1 || ignoreCase o = n - 1
        | isUpper (strAt pat k) = k
        | otherwise = choose (k + 1)
      delta = choose 1
      b = if n == 0 then 0 else ord (strAt pat delta)
      mask = if ignoreCase o then 223 else 255
  in Literal pat delta b mask (wholeWord o) (wholeLine o)

sameFolded :: Str -> Str -> Int -> Int -> Bool
sameFolded pat s i k
  | k == strLen pat = True
  | lower (strAt pat k) /= lower (strAt s (i + k)) = False
  | otherwise = sameFolded pat s i (k + 1)

findLiteral :: Literal -> Str -> Int -> Int
findLiteral lit@(Literal pat delta b mask word exact) s start =
  let m = strLen pat
      n = strLen s
      -- Keep the masks constant so exact searches need no vector AND.
      i = if m == 0 then start
          else if mask == 255 then candidate s start delta (ord (strAt pat 0)) b 255 255
          else candidate s start delta (ord (strAt pat 0)) b 223 223
      j = i + m
  in if j > n then -1
     else if (if mask /= 255 then sameFolded pat s i 0 else strEq pat (strSlice s i m))
          && (not exact || ((i == 0 || strAt s (i - 1) == '\n') && (j == n || strAt s j == '\n')))
          && (not word || ((i == 0 || not (RE.wordChar (strAt s (i - 1)))) && (j == n || not (RE.wordChar (strAt s j)))))
     then i
     else findLiteral lit s (i + 1)

data Pattern = Fixed Literal | Regular RE.Regex

compile :: Options -> Str -> IO Pattern
compile o p =
  if fixed o || not (any (\c -> elem c ("^$.*+?()[]{}|\\" :: String)) (strToChars p))
  then return (Fixed (literal o p))
  else case RE.compile (ignoreCase o) (wholeWord o) (wholeLine o) p of
    Left err -> failWith err
    Right rx -> return (Regular rx)

selected :: Pattern -> Bool -> Str -> Bool
selected (Regular rx) inv line = RE.matches rx line /= inv
selected (Fixed lit) inv line = (findLiteral lit line 0 >= 0) /= inv

-- A nonempty literal cannot span LF. Skip nonmatching lines altogether,
-- and advance to the following line even if the current one has many hits.
countHits :: Literal -> Str -> Int -> Int -> Int -> Int
countHits lit s width start acc =
  let hit = findLiteral lit s start
  in if hit < 0 then acc
     else countHits lit s width (lineEnd s (hit + width) + 1) (acc + 1)

-- candidate stops at the start of the scalar tail if no vector matched.
-- Rewind to the start of that line, so even a partial last block is tested.
possibleLine :: Pattern -> Str -> Int -> Int
possibleLine (Regular rx) s i =
  case RE.plan rx of
    RE.Leading a mask ->
      if i == 0 then 0 else lineStart s (candidate s (i - 1) 1 10 a 255 mask + 1)
    RE.Suffix a b -> lineStart s (candidate s i 1 a b 255 255)
    RE.EveryLine -> i
possibleLine _ _ i = i

countLines :: Pattern -> Bool -> Str -> Int -> Int -> Int
countLines pat inv s i acc =
  if i >= strLen s then acc
  else
    let start = if inv then i else possibleLine pat s i
        end = lineEnd s start
        hit = selected pat inv (strSlice s start (end - start))
    in countLines pat inv s (end + 1) (if hit then acc + 1 else acc)

-- Keep the second pass for inverted counts local to the cache.
countInverted :: Literal -> Str -> Int -> Int -> Int -> Int
countInverted lit s width i acc =
  if i >= strLen s then acc
  else
    let cut = i + 65536
        end = if cut >= strLen s then strLen s else min (strLen s) (lineEnd s cut + 1)
        block = strSlice s i (end - i)
        total = countLF s i end (if strAt s (end - 1) == '\n' then 0 else 1)
    in countInverted lit s width end (acc + total - countHits lit block width 0 0)

countChunk :: Pattern -> Bool -> Str -> Int
countChunk pat inv s = case pat of
  Fixed lit@(Literal p _ _ _ _ _) | strLen p > 0 ->
    if inv then countInverted lit s (strLen p) 0 0
    else countHits lit s (strLen p) 0 0
  _ -> countLines pat inv s 0 0

-- Each slice includes one byte of lookbehind and up to 1023 bytes
-- of lookahead. Only the window owning the start of a line may count it.
grain :: Int
grain = 57344

windows :: Str -> Int -> Int -> [Str]
windows s first blocks =
  let go k buf =
        if k == blocks then buf
        else
          let lo = max 0 ((first + k) * grain - 1)
              end = min (strLen s) ((first + k + 1) * grain + 1023)
          in go (k + 1) (primListPoke buf k (strSlice s lo (end - lo)))
  in go 0 (primListAlloc blocks)

chunk :: Str -> Str -> Int -> Str
chunk s local k =
  let base = max 0 (k * grain - 1)
      hi = min (strLen s) ((k + 1) * grain) - base
      start = if k == 0 then 0 else lineEnd (strSlice local 0 hi) 0 + 1
  in if start >= hi then ""
     else if base + hi == strLen s || strAt local (hi - 1) == '\n' then
       strSlice local start (hi - start)
     else
       let end = lineEnd local hi
       in if end < strLen local || base + end == strLen s then
         strSlice local start (min (strLen local) (end + 1) - start)
          else
            -- The line exceeds the lookahead. Recover its full extent
            -- from the original view, without rereading it in later chunks.
            let stop = min (strLen s) (lineEnd s (base + end) + 1)
            in strSlice s (base + start) (stop - base - start)

prefix :: Bool -> Str -> IO ()
prefix withPath path = when withPath $ do
  putStr path
  putChar ':'

-- Return the next selected line's interval and 1-based number. Only count
-- skipped newlines if the number will actually be printed.
nextLine :: Options -> Pattern -> Str -> Int -> Int -> (Int, Int, Int)
nextLine o pat s i line =
  if i >= strLen s then (-1, 0, 0)
  else case pat of
    Fixed lit@(Literal p _ _ _ _ _) | not (invert o) && strLen p > 0 ->
      let hit = findLiteral lit s i
      in if hit < 0 then (-1, 0, 0)
         else if quiet o || listFiles o then (hit, hit, 0)
         else (lineStart s hit, lineEnd s (hit + strLen p), if numbered o then countLF s i hit line else line)
    _ ->
      let start = if invert o then i else possibleLine pat s i
          end = lineEnd s start
          num = if numbered o then countLF s i start line else line
      in if selected pat (invert o) (strSlice s start (end - start)) then (start, end, num)
         else nextLine o pat s (end + 1) (num + 1)

emitBlock :: Options -> Pattern -> Bool -> Str -> Str -> Int -> IO (Bool, Int)
emitBlock o pat withPath path s first =
  let go i line found = do
        let (start, end, num) = nextLine o pat s i line
        if start < 0 then return (found, if numbered o then countLF s i (strLen s) line else line)
        else if quiet o then return (True, line)
        else if listFiles o then do
          putStrLn path
          return (True, line)
        else do
          prefix withPath path
          when (numbered o) $ do
            putInt num
            putChar ':'
          putStrLn (strSlice s start (end - start))
          go (end + 1) (num + 1) True
  in go 0 first False

-- Stop at the final complete line, preserving line numbers across blocks.
readBlock :: Str -> Int -> IO Str
readBlock s i = do
  t <- readWindow (strSlice s i (min 131072 (strLen s - i)))
  let len = if i + strLen t == strLen s then strLen t else lineStart t (strLen t)
  return (if len > 0 then strSlice t 0 len
          else strSlice s i (min (strLen s) (lineEnd s (i + strLen t) + 1) - i))

emit :: Options -> Pattern -> Bool -> Str -> Str -> IO Bool
emit o pat withPath path s =
  let run i line = withRegion (256 * 1024) $ do
        block <- readBlock s i
        (hit, next) <- emitBlock o pat withPath path block line
        return (hit, next, i + strLen block)
      go i line found =
        if i >= strLen s then return found
        else do
          (hit, next, end) <- run i line
          if hit && (quiet o || listFiles o) then return True
          else go end next (hit || found)
  in if strLen s < 524288 then fst <$> emitBlock o pat withPath path s 1
     else go 0 1 False

countFile :: Options -> Pattern -> Str -> IO Int
countFile o pat s =
  let count t = countChunk pat (invert o) t
      readPart i = withRegion (256 * 1024) $ do
        block <- readBlock s i
        return (count block, i + strLen block)
      serial i total =
        if i >= strLen s then return total
        else do
          (value, next) <- readPart i
          serial next (total + value)
      blocks = 1 + quot (strLen s - 1) grain
      batch j n = withRegion 65536 $
        return (parWindowSum (workers o) (\t k -> count (chunk s t (j + k))) (windows s j n))
      parallel j total =
        if j == blocks then return total
        else do
          let n = min 2048 (blocks - j)
          value <- batch j n
          parallel (j + n) (total + value)
  in if strLen s < 524288 then return (count s)
     else if workers o == 1 then serial 0 0
     else parallel 0 0

search :: Options -> Pattern -> Bool -> Str -> Str -> IO Bool
search o pat withPath path s =
  if countOnly o && not (quiet o || listFiles o) then do
    n <- countFile o pat s
    when (n > 0 || includeZero o) $ do
      prefix withPath path
      printInt n
    return (n > 0)
  else emit o pat withPath path s

-- A mapping or small-file copy stays valid through the worker join.
file :: Options -> Pattern -> Bool -> Str -> IO Int
file o pat withPath path = withRegion (800 * 1024 * 1024) $ do
  let run name s = do
        hit <- search o pat withPath name s
        return (if hit then 0 else 1)
  if path == "-" then do
    s <- IO (\w -> primHGetContents 0 w)
    run "<stdin>" s
  else do
    input <- readFileView path
    case input of
      Just s -> run path s
      Nothing -> do
        ePutStrLn (strAppend "fhgrep: cannot read regular file " path)
        return 2

main :: IO ()
main = withRegion (1024 * 1024 * 1024) $ do
  IO (\w -> primHSetBuf 1 2 65536 w)
  args <- getArgs
  (o, p, paths) <- parse defaults args
  when (elem '\n' (strToChars p)) (failWith "newline in pattern")
  pat <- compile o p
  let withPath = maybe (length paths > 1) id (filenames o)
      go [] status = exitWith status
      go (x : xs) status = do
        rc <- file o pat withPath x
        if quiet o && rc == 0 then exitWith 0
        else go xs (if status == 2 || rc == 2 then 2 else min status rc)
  go (if null paths then ["-"] else paths) 1
