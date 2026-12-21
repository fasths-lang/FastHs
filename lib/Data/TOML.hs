module Data.TOML
  ( TomlValue(..)
  , TomlTable
  , parseToml
  , renderToml
  , lookupPath
  ) where

import FastPrelude
import qualified Data.Map as M

-- Practical TOML v1.0 parser and serializer (pure strict FastHs, zero malloc):
-- supports comments, bare/quoted/dotted keys, [table], [[array_of_tables]],
-- basic/literal/multiline strings, hex/oct/bin/underscored ints, floats,
-- booleans, nested arrays, and inline tables.

type TomlTable = M.Map String TomlValue

data TomlValue
  = TString String
  | TInt Int
  | TFloat Double
  | TBool Bool
  | TArray [TomlValue]
  | TTable TomlTable
  deriving (Eq, Show)

lookupPath :: [String] -> TomlTable -> Maybe TomlValue
lookupPath [] tbl = Just (TTable tbl)
lookupPath [k] tbl = M.lookup k tbl
lookupPath (k:ks) tbl =
  case M.lookup k tbl of
    Just (TTable sub) -> lookupPath ks sub
    _                 -> Nothing

-- =========================================================================
-- Tokenizer / Recursive-Descent Parser
-- =========================================================================

isBareKeyChar :: Char -> Bool
isBareKeyChar c = isAlphaNum c || c == '_' || c == '-'

skipHSp :: Str -> Int -> Int -> Int
skipHSp s n i =
  if i < n && (strAt s i == ' ' || strAt s i == '\t') then skipHSp s n (i + 1) else i

skipComment :: Str -> Int -> Int -> Int
skipComment s n i =
  if i < n && strAt s i == '#' then
    let go j = if j < n && strAt s j /= '\n' then go (j + 1) else j
    in go (i + 1)
  else i

skipWsAndComments :: Str -> Int -> Int -> Int
skipWsAndComments s n i0 =
  let i = skipHSp s n i0
  in if i >= n then i
     else let c = strAt s i
          in if c == '\n' || c == '\r' then skipWsAndComments s n (i + 1)
             else if c == '#' then skipWsAndComments s n (skipComment s n i)
             else i

skipLineRest :: Str -> Int -> Int -> Either String Int
skipLineRest s n i0 =
  let i1 = skipComment s n (skipHSp s n i0)
  in if i1 >= n then Right i1
     else let c = strAt s i1
          in if c == '\n' then Right (i1 + 1)
             else if c == '\r' then
               Right (if i1 + 1 < n && strAt s (i1 + 1) == '\n' then i1 + 2 else i1 + 1)
             else Left ("TOML: unexpected trailing character '" ++ [c] ++ "'")

hexVal :: Char -> Maybe Int
hexVal c
  | c >= '0' && c <= '9' = Just (ord c - ord '0')
  | c >= 'a' && c <= 'f' = Just (ord c - ord 'a' + 10)
  | c >= 'A' && c <= 'F' = Just (ord c - ord 'A' + 10)
  | otherwise            = Nothing

parseHexN :: Str -> Int -> Int -> Int -> Either String (Int, Int)
parseHexN s n i cnt = go 0 i 0
  where
    go k p acc
      | k >= cnt  = Right (acc, p)
      | p >= n    = Left "TOML: truncated unicode escape"
      | otherwise =
          case hexVal (strAt s p) of
            Nothing -> Left "TOML: invalid hex digit in unicode escape"
            Just v  -> go (k + 1) (p + 1) (acc * 16 + v)

parseEscape :: Str -> Int -> Int -> Either String (Char, Int)
parseEscape s n i =
  if i >= n then Left "TOML: unterminated escape"
  else
    let c = strAt s i
    in if c == 'n' then Right ('\n', i + 1)
       else if c == 'r' then Right ('\r', i + 1)
       else if c == 't' then Right ('\t', i + 1)
       else if c == 'b' then Right ('\b', i + 1)
       else if c == 'f' then Right ('\f', i + 1)
       else if c == '"' then Right ('"', i + 1)
       else if c == '\\' then Right ('\\', i + 1)
       else if c == 'u' then do
         (cp, j) <- parseHexN s n (i + 1) 4
         Right (chr cp, j)
       else if c == 'U' then do
         (cp, j) <- parseHexN s n (i + 1) 8
         Right (chr cp, j)
       else Left ("TOML: invalid escape \\" ++ [c])

parseBasicStr :: Str -> Int -> Int -> Either String (String, Int)
parseBasicStr s n i0 =
  if i0 + 2 < n && strAt s i0 == '"' && strAt s (i0 + 1) == '"' && strAt s (i0 + 2) == '"' then
    let iStart0 = i0 + 3
        iStart = if iStart0 < n && strAt s iStart0 == '\n' then iStart0 + 1
                 else if iStart0 + 1 < n && strAt s iStart0 == '\r' && strAt s (iStart0 + 1) == '\n' then iStart0 + 2
                 else iStart0
        go i acc =
          if i >= n then Left "TOML: unterminated multiline string"
          else if i + 2 < n && strAt s i == '"' && strAt s (i + 1) == '"' && strAt s (i + 2) == '"' then
            Right (reverse acc, i + 3)
          else if strAt s i == '\\' then
            let j = skipHSp s n (i + 1)
            in if j < n && (strAt s j == '\n' || strAt s j == '\r') then
                 go (skipWsNoComment s n j) acc
               else do
                 (ch, nxt) <- parseEscape s n (i + 1)
                 go nxt (ch : acc)
          else go (i + 1) (strAt s i : acc)
    in go iStart []
  else
    let go i acc =
          if i >= n then Left "TOML: unterminated string"
          else let c = strAt s i
               in if c == '"' then Right (reverse acc, i + 1)
                  else if c == '\n' then Left "TOML: newline in basic string"
                  else if c == '\\' then do
                    (ch, nxt) <- parseEscape s n (i + 1)
                    go nxt (ch : acc)
                  else go (i + 1) (c : acc)
    in go (i0 + 1) []

skipWsNoComment :: Str -> Int -> Int -> Int
skipWsNoComment s n i =
  if i < n && (strAt s i == ' ' || strAt s i == '\t' || strAt s i == '\n' || strAt s i == '\r')
  then skipWsNoComment s n (i + 1)
  else i

parseLiteralStr :: Str -> Int -> Int -> Either String (String, Int)
parseLiteralStr s n i0 =
  if i0 + 2 < n && strAt s i0 == '\'' && strAt s (i0 + 1) == '\'' && strAt s (i0 + 2) == '\'' then
    let iStart0 = i0 + 3
        iStart = if iStart0 < n && strAt s iStart0 == '\n' then iStart0 + 1
                 else if iStart0 + 1 < n && strAt s iStart0 == '\r' && strAt s (iStart0 + 1) == '\n' then iStart0 + 2
                 else iStart0
        go i acc =
          if i >= n then Left "TOML: unterminated multiline literal string"
          else if i + 2 < n && strAt s i == '\'' && strAt s (i + 1) == '\'' && strAt s (i + 2) == '\'' then
            Right (reverse acc, i + 3)
          else go (i + 1) (strAt s i : acc)
    in go iStart []
  else
    let go i acc =
          if i >= n then Left "TOML: unterminated literal string"
          else let c = strAt s i
               in if c == '\'' then Right (reverse acc, i + 1)
                  else if c == '\n' then Left "TOML: newline in literal string"
                  else go (i + 1) (c : acc)
    in go (i0 + 1) []

parseKeySeg :: Str -> Int -> Int -> Either String (String, Int)
parseKeySeg s n i0 =
  let i = skipHSp s n i0
  in if i >= n then Left "TOML: expected key"
     else let c = strAt s i
          in if c == '"' then parseBasicStr s n i
             else if c == '\'' then parseLiteralStr s n i
             else if isBareKeyChar c then
               let go j = if j < n && isBareKeyChar (strAt s j) then go (j + 1) else j
                   e = go i
               in Right (strToChars (strSlice s i (e - i)), e)
             else Left ("TOML: invalid key character '" ++ [c] ++ "'")

parseKeyPath :: Str -> Int -> Int -> Either String ([String], Int)
parseKeyPath s n i0 = do
  (k0, i1) <- parseKeySeg s n i0
  go i1 [k0]
  where
    go i acc =
      let j = skipHSp s n i
      in if j < n && strAt s j == '.' then do
           (k, i2) <- parseKeySeg s n (j + 1)
           go i2 (k : acc)
         else Right (reverse acc, j)

parseRadix :: Int -> String -> Either String Int
parseRadix base cs0 =
  let cs = filter (\c -> c /= '_') cs0
      digitV c
        | c >= '0' && c <= '9' = let v = ord c - ord '0' in if v < base then Just v else Nothing
        | c >= 'a' && c <= 'f' = let v = ord c - ord 'a' + 10 in if v < base then Just v else Nothing
        | c >= 'A' && c <= 'F' = let v = ord c - ord 'A' + 10 in if v < base then Just v else Nothing
        | otherwise            = Nothing
      go [] acc = Right acc
      go (c:rs) acc =
        case digitV c of
          Just v  -> go rs (acc * base + v)
          Nothing -> Left ("TOML: invalid base-" ++ show base ++ " integer")
  in if null cs then Left "TOML: empty integer" else go cs 0

parseNumOrBool :: Str -> Int -> Int -> Either String (TomlValue, Int)
parseNumOrBool s n i0 =
  let stopCh c = c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '#' || c == ',' || c == ']' || c == '}'
      go j = if j < n && not (stopCh (strAt s j)) then go (j + 1) else j
      e = go i0
      tok = strToChars (strSlice s i0 (e - i0))
  in if tok == "true" then Right (TBool True, e)
     else if tok == "false" then Right (TBool False, e)
     else if length tok > 2 && take 2 tok == "0x" then do
       v <- parseRadix 16 (drop 2 tok)
       Right (TInt v, e)
     else if length tok > 2 && take 2 tok == "0o" then do
       v <- parseRadix 8 (drop 2 tok)
       Right (TInt v, e)
     else if length tok > 2 && take 2 tok == "0b" then do
       v <- parseRadix 2 (drop 2 tok)
       Right (TInt v, e)
     else
       let clean = filter (\c -> c /= '_') tok
           isFlt = elem '.' clean || elem 'e' clean || elem 'E' clean
       in if isFlt then
            case readMaybe clean :: Maybe Double of
              Just d  -> Right (TFloat d, e)
              Nothing -> Left ("TOML: invalid float: " ++ tok)
          else
            let (neg, body) = case clean of
                                ('-':rs) -> (True, rs)
                                ('+':rs) -> (False, rs)
                                _        -> (False, clean)
            in if null body || not (all isDigit body) then Left ("TOML: invalid value: " ++ tok)
               else do
                 v <- parseRadix 10 body
                 Right (TInt (if neg then negate v else v), e)

parseValue :: Str -> Int -> Int -> Either String (TomlValue, Int)
parseValue s n i0 =
  let i = skipHSp s n i0
  in if i >= n then Left "TOML: unexpected EOF in value"
     else let c = strAt s i
          in if c == '"' then do
               (st, j) <- parseBasicStr s n i
               Right (TString st, j)
             else if c == '\'' then do
               (st, j) <- parseLiteralStr s n i
               Right (TString st, j)
             else if c == '[' then parseArray s n (i + 1)
             else if c == '{' then parseInlineTable s n (i + 1)
             else parseNumOrBool s n i

parseArray :: Str -> Int -> Int -> Either String (TomlValue, Int)
parseArray s n i0 = go i0 []
  where
    go i acc =
      let j = skipWsAndComments s n i
      in if j >= n then Left "TOML: unterminated array"
         else if strAt s j == ']' then Right (TArray (reverse acc), j + 1)
         else do
           (v, j1) <- parseValue s n j
           let j2 = skipWsAndComments s n j1
           if j2 >= n then Left "TOML: unterminated array"
           else if strAt s j2 == ',' then go (j2 + 1) (v : acc)
           else if strAt s j2 == ']' then Right (TArray (reverse (v : acc)), j2 + 1)
           else Left ("TOML: expected ',' or ']' in array")

parseInlineTable :: Str -> Int -> Int -> Either String (TomlValue, Int)
parseInlineTable s n i0 = go i0 M.empty
  where
    go i tbl =
      let j = skipHSp s n i
      in if j >= n then Left "TOML: unterminated inline table"
         else if strAt s j == '}' then Right (TTable tbl, j + 1)
         else do
           (kp, j1) <- parseKeyPath s n j
           let j2 = skipHSp s n j1
           if j2 >= n || strAt s j2 /= '=' then Left "TOML: expected '=' in inline table"
           else do
             (v, j3) <- parseValue s n (j2 + 1)
             tbl1 <- insertAtPath kp v tbl
             let j4 = skipHSp s n j3
             if j4 >= n then Left "TOML: unterminated inline table"
             else if strAt s j4 == ',' then go (j4 + 1) tbl1
             else if strAt s j4 == '}' then Right (TTable tbl1, j4 + 1)
             else Left "TOML: expected ',' or '}' in inline table"

-- Insert value at dotted path, navigating into the last element of any array-of-tables along the way.
insertAtPath :: [String] -> TomlValue -> TomlTable -> Either String TomlTable
insertAtPath [] _ tbl = Right tbl
insertAtPath [k] v tbl = Right (M.insert k v tbl)
insertAtPath (k:ks) v tbl =
  case M.lookup k tbl of
    Nothing -> do
      sub <- insertAtPath ks v M.empty
      Right (M.insert k (TTable sub) tbl)
    Just (TTable sub) -> do
      sub1 <- insertAtPath ks v sub
      Right (M.insert k (TTable sub1) tbl)
    Just (TArray xs) ->
      case reverse xs of
        (TTable lastT : revInit) -> do
          lastT' <- insertAtPath ks v lastT
          Right (M.insert k (TArray (reverse (TTable lastT' : revInit))) tbl)
        _ -> Left ("TOML: cannot index into non-table array at '" ++ k ++ "'")
    Just _ -> Left ("TOML: key conflict at '" ++ k ++ "'")

ensureTablePath :: [String] -> TomlTable -> Either String TomlTable
ensureTablePath [] tbl = Right tbl
ensureTablePath (k:ks) tbl =
  case M.lookup k tbl of
    Nothing -> do
      sub <- ensureTablePath ks M.empty
      Right (M.insert k (TTable sub) tbl)
    Just (TTable sub) -> do
      sub1 <- ensureTablePath ks sub
      Right (M.insert k (TTable sub1) tbl)
    Just (TArray xs) ->
      case reverse xs of
        (TTable lastT : revInit) -> do
          lastT' <- ensureTablePath ks lastT
          Right (M.insert k (TArray (reverse (TTable lastT' : revInit))) tbl)
        _ -> Left ("TOML: table path conflicts with array at '" ++ k ++ "'")
    Just _ -> Left ("TOML: table path conflicts with value at '" ++ k ++ "'")

appendArrayTable :: [String] -> TomlTable -> Either String TomlTable
appendArrayTable [] tbl = Right tbl
appendArrayTable [k] tbl =
  case M.lookup k tbl of
    Nothing          -> Right (M.insert k (TArray [TTable M.empty]) tbl)
    Just (TArray xs) -> Right (M.insert k (TArray (xs ++ [TTable M.empty])) tbl)
    Just _           -> Left ("TOML: [[table]] conflicts with non-array at '" ++ k ++ "'")
appendArrayTable (k:ks) tbl =
  case M.lookup k tbl of
    Nothing -> do
      sub <- appendArrayTable ks M.empty
      Right (M.insert k (TTable sub) tbl)
    Just (TTable sub) -> do
      sub1 <- appendArrayTable ks sub
      Right (M.insert k (TTable sub1) tbl)
    Just (TArray xs) ->
      case reverse xs of
        (TTable lastT : revInit) -> do
          lastT' <- appendArrayTable ks lastT
          Right (M.insert k (TArray (reverse (TTable lastT' : revInit))) tbl)
        _ -> Left ("TOML: [[table]] parent conflict at '" ++ k ++ "'")
    Just _ -> Left ("TOML: [[table]] parent conflict at '" ++ k ++ "'")

parseToml :: String -> Either String TomlTable
parseToml src =
  let s = strFromChars src
      n = strLen s
      go i curSec tbl =
        let j = skipWsAndComments s n i
        in if j >= n then Right tbl
           else if strAt s j == '[' then
             if j + 1 < n && strAt s (j + 1) == '[' then do
               (kp, j1) <- parseKeyPath s n (j + 2)
               let j2 = skipHSp s n j1
               if j2 + 1 >= n || strAt s j2 /= ']' || strAt s (j2 + 1) /= ']'
               then Left "TOML: expected ']]'"
               else do
                 j3 <- skipLineRest s n (j2 + 2)
                 tbl1 <- appendArrayTable kp tbl
                 go j3 kp tbl1
             else do
               (kp, j1) <- parseKeyPath s n (j + 1)
               let j2 = skipHSp s n j1
               if j2 >= n || strAt s j2 /= ']' then Left "TOML: expected ']'"
               else do
                 j3 <- skipLineRest s n (j2 + 1)
                 tbl1 <- ensureTablePath kp tbl
                 go j3 kp tbl1
           else do
             (kp, j1) <- parseKeyPath s n j
             let j2 = skipHSp s n j1
             if j2 >= n || strAt s j2 /= '=' then Left "TOML: expected '=' after key"
             else do
               (v, j3) <- parseValue s n (j2 + 1)
               j4 <- skipLineRest s n j3
               tbl1 <- insertAtPath (curSec ++ kp) v tbl
               go j4 curSec tbl1
  in go 0 [] M.empty

-- =========================================================================
-- Serializer
-- =========================================================================

escapeTomlStr :: String -> String
escapeTomlStr cs = '"' : go cs ++ "\""
  where
    go [] = []
    go (c:rs)
      | c == '"'  = '\\' : '"'  : go rs
      | c == '\\' = '\\' : '\\' : go rs
      | c == '\n' = '\\' : 'n'  : go rs
      | c == '\r' = '\\' : 'r'  : go rs
      | c == '\t' = '\\' : 't'  : go rs
      | otherwise = c : go rs

formatKey :: String -> String
formatKey k =
  if not (null k) && all isBareKeyChar k then k else escapeTomlStr k

renderInlineVal :: TomlValue -> String
renderInlineVal (TString s) = escapeTomlStr s
renderInlineVal (TInt n)    = show n
renderInlineVal (TFloat d)  = show d
renderInlineVal (TBool b)   = if b then "true" else "false"
renderInlineVal (TArray vs) = "[" ++ intercalate ", " (map renderInlineVal vs) ++ "]"
renderInlineVal (TTable m)  =
  "{ " ++ intercalate ", " (map (\(k, v) -> formatKey k ++ " = " ++ renderInlineVal v) (M.toList m)) ++ " }"

intercalate :: String -> [String] -> String
intercalate _   []     = ""
intercalate _   [x]    = x
intercalate sep (x:xs) = x ++ sep ++ intercalate sep xs

isTableVal :: TomlValue -> Bool
isTableVal (TTable _) = True
isTableVal _          = False

renderSection :: [String] -> TomlTable -> [String]
renderSection pfx tbl =
  let kvs = M.toList tbl
      scalars = filter (\(_, v) -> not (isTableVal v)) kvs
      subtabs = filter (\(_, v) -> isTableVal v) kvs
      hdr = if null pfx then [] else ["[" ++ intercalate "." (map formatKey pfx) ++ "]"]
      scLines = map (\(k, v) -> formatKey k ++ " = " ++ renderInlineVal v) scalars
      subLines = concatMap (\(k, v) -> case v of { TTable sub -> "" : renderSection (pfx ++ [k]) sub; _ -> [] }) subtabs
  in (if null pfx || not (null scalars) || null subtabs then hdr ++ scLines else []) ++ subLines

renderToml :: TomlTable -> String
renderToml tbl =
  let ls = renderSection [] tbl
      dropLeadBlank ("":rs) = dropLeadBlank rs
      dropLeadBlank xs      = xs
      out = dropLeadBlank ls
  in if null out then "" else intercalate "\n" out ++ "\n"
