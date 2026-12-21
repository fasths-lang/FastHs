module Text.Regex
  ( Regex
  , Match(..)
  , compileRegex
  , matchRegex
  , searchRegex
  , findAllRegex
  , replaceRegex
  , replaceAllRegex
  , splitRegex
  , (=~)
  ) where

import FastPrelude
import qualified Data.Char as C

-- Built-in regular expression engine (Thompson/NFA-style AST + anchored matcher).
-- Supports: literals, ., ^, $, *, +, ?, |, (...), [abc], [a-z], [^...],
--           \d, \D, \w, \W, \s, \S, and escaped metacharacters.

data CharClass
  = CCChar Char
  | CCRange Char Char
  | CCDigit
  | CCNonDigit
  | CCWord
  | CCNonWord
  | CCSpace
  | CCNonSpace

data RExpr
  = REmpty
  | RAny
  | RStart
  | REnd
  | RClass Bool [CharClass] -- True = negated
  | RSeq RExpr RExpr
  | RAlt RExpr RExpr
  | RStar RExpr
  | RPlus RExpr
  | ROpt RExpr

newtype Regex = Regex RExpr

data Match = Match
  { matchText  :: String
  , matchStart :: Int
  , matchEnd   :: Int
  } deriving (Eq, Show)

infix 4 =~

-- Regex Pattern Parser

parseAlt :: String -> Either String (RExpr, String)
parseAlt s = do
  (lhs, r1) <- parseSeq s
  case r1 of
    ('|' : r2) -> do
      (rhs, r3) <- parseAlt r2
      return (RAlt lhs rhs, r3)
    _ -> return (lhs, r1)

parseSeq :: String -> Either String (RExpr, String)
parseSeq s = go s []
  where
    go [] acc = return (combine (reverse acc), [])
    go r@(')' : _) acc = return (combine (reverse acc), r)
    go r@('|' : _) acc = return (combine (reverse acc), r)
    go r acc = do
      (atom, r1) <- parseQuant r
      go r1 (atom : acc)
    combine []     = REmpty
    combine [x]    = x
    combine (x:xs) = RSeq x (combine xs)

parseQuant :: String -> Either String (RExpr, String)
parseQuant s = do
  (atom, r1) <- parseAtom s
  let applyQ e ('*':rs) = applyQ (RStar e) rs
      applyQ e ('+':rs) = applyQ (RPlus e) rs
      applyQ e ('?':rs) = applyQ (ROpt e) rs
      applyQ e rs       = (e, rs)
  return (applyQ atom r1)

parseEscapeClass :: Char -> CharClass
parseEscapeClass 'd' = CCDigit
parseEscapeClass 'D' = CCNonDigit
parseEscapeClass 'w' = CCWord
parseEscapeClass 'W' = CCNonWord
parseEscapeClass 's' = CCSpace
parseEscapeClass 'S' = CCNonSpace
parseEscapeClass 'n' = CCChar '\n'
parseEscapeClass 'r' = CCChar '\r'
parseEscapeClass 't' = CCChar '\t'
parseEscapeClass c   = CCChar c

parseAtom :: String -> Either String (RExpr, String)
parseAtom [] = Left "unexpected end of regex"
parseAtom ('(' : rs) = do
  (inner, r1) <- parseAlt rs
  case r1 of
    (')' : r2) -> return (inner, r2)
    _          -> Left "unclosed '(' in regex"
parseAtom ('[' : rs) = parseBracket rs
parseAtom ('.' : rs) = return (RAny, rs)
parseAtom ('^' : rs) = return (RStart, rs)
parseAtom ('$' : rs) = return (REnd, rs)
parseAtom ('\\' : c : rs) = return (RClass False [parseEscapeClass c], rs)
parseAtom ('\\' : []) = Left "trailing backslash in regex"
parseAtom (c : rs) = return (RClass False [CCChar c], rs)

parseBracket :: String -> Either String (RExpr, String)
parseBracket s0 =
  let (neg, s1) = case s0 of { ('^':r) -> (True, r); _ -> (False, s0) }
      go [] _ = Left "unclosed '[' in regex"
      go (']' : rs) acc | not (null acc) = return (RClass neg (reverse acc), rs)
      go ('\\' : c : rs) acc = go rs (parseEscapeClass c : acc)
      go (a : '-' : b : rs) acc | b /= ']' = go rs (CCRange a b : acc)
      go (c : rs) acc = go rs (CCChar c : acc)
  in go s1 []

compileRegex :: String -> Either String Regex
compileRegex pat = do
  (re, rest) <- parseAlt pat
  if null rest then Right (Regex re)
  else Left ("unexpected trailing pattern: " ++ rest)

-- Matching Engine

isWordChar :: Char -> Bool
isWordChar c = C.isAlphaNum c || c == '_'

matchCCItem :: CharClass -> Char -> Bool
matchCCItem (CCChar x)    c = c == x
matchCCItem (CCRange a b) c = c >= a && c <= b
matchCCItem CCDigit       c = C.isDigit c
matchCCItem CCNonDigit    c = not (C.isDigit c)
matchCCItem CCWord        c = isWordChar c
matchCCItem CCNonWord     c = not (isWordChar c)
matchCCItem CCSpace       c = C.isSpace c
matchCCItem CCNonSpace    c = not (C.isSpace c)

matchClass :: Bool -> [CharClass] -> Char -> Bool
matchClass neg items c =
  let hit = any (\it -> matchCCItem it c) items
  in if neg then not hit else hit

-- Returns all reachable end positions (longest-first) starting at index i.
evalAt :: RExpr -> Str -> Int -> Int -> [Int]
evalAt re bs n i =
  case re of
    REmpty -> [i]
    RStart -> if i == 0 then [i] else []
    REnd   -> if i == n then [i] else []
    RAny   -> if i < n && strAt bs i /= '\n' then [i + 1] else []
    RClass neg cs ->
      if i < n && matchClass neg cs (strAt bs i) then [i + 1] else []
    RSeq a b ->
      let mids = evalAt a bs n i
      in dedupInts (concatMap (\m -> evalAt b bs n m) mids)
    RAlt a b ->
      dedupInts (evalAt a bs n i ++ evalAt b bs n i)
    ROpt a ->
      dedupInts (evalAt a bs n i ++ [i])
    RStar a ->
      -- Greedy: collect reachable chain longest-first, guarding zero-width loops
      let step cur acc =
            let nexts = filter (> cur) (evalAt a bs n cur)
            in case nexts of
                 [] -> acc
                 _  -> foldl (\a0 nx -> if elem nx a0 then a0 else step nx (nx : a0)) acc nexts
      in dedupInts (step i [i])
    RPlus a ->
      let firsts = evalAt a bs n i
      in dedupInts (concatMap (\m -> evalAt (RStar a) bs n m) firsts)

dedupInts :: [Int] -> [Int]
dedupInts xs =
  let go [] seen acc = reverse acc
      go (y:ys) seen acc =
        if elem y seen then go ys seen acc
        else go ys (y : seen) (y : acc)
  in go xs [] []

-- Does the ENTIRE string match the regex?
matchRegex :: Regex -> String -> Bool
matchRegex (Regex re) input =
  let bs = strFromChars input
      n  = strLen bs
  in elem n (evalAt re bs n 0)

-- Find first match anywhere in input (leftmost, longest).
searchFrom :: Regex -> Str -> Int -> Int -> Maybe Match
searchFrom (Regex re) bs n start0 = go start0
  where
    go i
      | i > n = Nothing
      | otherwise =
          case evalAt re bs n i of
            [] -> go (i + 1)
            ends ->
              let best = foldl (\a b -> if b > a then b else a) (head ends) ends
              in Just (Match (strToChars (strSlice bs i (best - i))) i best)

searchRegex :: Regex -> String -> Maybe Match
searchRegex rx input =
  let bs = strFromChars input
  in searchFrom rx bs (strLen bs) 0

findAllRegex :: Regex -> String -> [Match]
findAllRegex rx input =
  let bs = strFromChars input
      n  = strLen bs
      go i acc =
        if i > n then reverse acc
        else case searchFrom rx bs n i of
               Nothing -> reverse acc
               Just m@(Match _ s e) ->
                 let nextI = if e > s then e else e + 1
                 in go nextI (m : acc)
  in go 0 []

replaceRegex :: Regex -> String -> String -> String
replaceRegex rx repl input =
  let bs = strFromChars input
      n  = strLen bs
  in case searchFrom rx bs n 0 of
       Nothing -> input
       Just (Match _ s e) ->
         strToChars (strSlice bs 0 s) ++ repl ++ strToChars (strSlice bs e (n - e))

replaceAllRegex :: Regex -> String -> String -> String
replaceAllRegex rx repl input =
  let bs = strFromChars input
      n  = strLen bs
      ms = findAllRegex rx input
      go _ [] acc = strConcat (reverse acc)
      go cur (Match _ s e : rest) acc =
        let seg = strSlice bs cur (s - cur)
            acc1 = strFromChars repl : seg : acc
        in go e rest acc1
      finish [] = input
      finish allMs =
        let lastEnd = matchEnd (last allMs)
            tailSeg = strSlice bs lastEnd (n - lastEnd)
        in strToChars (strAppend (go 0 allMs []) tailSeg)
  in finish ms

splitRegex :: Regex -> String -> [String]
splitRegex rx input =
  let bs = strFromChars input
      n  = strLen bs
      ms = findAllRegex rx input
      go cur [] acc = reverse (strToChars (strSlice bs cur (n - cur)) : acc)
      go cur (Match _ s e : rest) acc =
        go e rest (strToChars (strSlice bs cur (s - cur)) : acc)
  in go 0 ms []

-- Convenience operator: `str =~ pattern` (True if pattern matches anywhere in str).
(=~) :: String -> String -> Bool
input =~ pat =
  case compileRegex pat of
    Left err -> panic (strFromChars ("Text.Regex.(=~): " ++ err))
    Right rx -> case searchRegex rx input of { Just _ -> True; Nothing -> False }
