module Data.Aeson
  ( Value(..)
  , Object
  , Array
  , Pair
  , Result(..)
  , Parser
  , ToJSON(..)
  , FromJSON(..)
  , parseEither
  , parseMaybe
  , decode
  , eitherDecode
  , decodeValue
  , decodeValueStr
  , Scalar(..), decodeRecord, encodeRecord
  , foldObjectArray
  , sumObjectColumns
  , eitherDecodeStr
  , encode
  , encodePretty
  , object
  , (.=)
  , (.:)
  , (.:?)
  , (.!=)
  , withObject
  , withArray
  , withText
  , withNumber
  , withBool
  ) where

import FastPrelude
import Data.ByteScan (validUTF8)
import Data.JSON.Scan (stringEnd)
import qualified Data.Char as C
import qualified Data.List as L
import qualified Data.Map as M

-- Full RFC 8259 JSON representation, parser, serializer, and aeson-style typeclasses.

type Object = [(String, Value)]
type Array  = [Value]
type Pair   = (String, Value)

data Value
  = Object Object
  | Array Array
  | String String
  | Number Double
  | ExactNumber Str
  | Bool Bool
  | Null

-- Compare nested objects without recursing through the pair instance.
data Comparison = Values Value Value | Arrays Array Array | Objects Object Object

instance Eq Value where
  x == y =
    let go [] = True
        go (job:rest) = case job of
          Values a b -> case a of
            Null -> case b of { Null -> go rest; _ -> False }
            Bool p -> case b of { Bool q -> if p == q then go rest else False; _ -> False }
            String p -> case b of { String q -> if p == q then go rest else False; _ -> False }
            Number p -> case b of { Number q -> if p == q then go rest else False; _ -> False }
            ExactNumber p -> case b of { ExactNumber q -> if p == q then go rest else False; _ -> False }
            Array p -> case b of { Array q -> go (Arrays p q:rest); _ -> False }
            Object p -> case b of { Object q -> go (Objects p q:rest); _ -> False }
          Arrays xs ys -> case xs of
            [] -> if null ys then go rest else False
            a:as -> case ys of
              [] -> False
              b:bs -> go (Values a b:Arrays as bs:rest)
          Objects xs ys -> case xs of
            [] -> if null ys then go rest else False
            (k,a):as -> case ys of
              [] -> False
              (j,b):bs -> if k == j then go (Values a b:Objects as bs:rest) else False
    in go [Values x y]

instance Show Value where
  show = encode

data Result a
  = Error String
  | Success a
  deriving (Eq, Show)

instance Functor Result where
  fmap _ (Error e)   = Error e
  fmap f (Success a) = Success (f a)

instance Applicative Result where
  pure = Success
  Error e   <*> _         = Error e
  _         <*> Error e   = Error e
  Success f <*> Success x = Success (f x)

instance Monad Result where
  Error e   >>= _ = Error e
  Success a >>= k = k a
  listMapM f xs =
    let go [] acc = Success (reverse acc)
        go (x:rest) acc = case f x of
          Error e -> Error e
          Success y -> go rest (y:acc)
    in go xs []

instance MonadFail Result where
  fail = Error

type Parser a = Result a

parseEither :: (a -> Parser b) -> a -> Either String b
parseEither f x =
  case f x of
    Error e   -> Left e
    Success b -> Right b

parseMaybe :: (a -> Parser b) -> a -> Maybe b
parseMaybe f x =
  case f x of
    Error _   -> Nothing
    Success b -> Just b

infixr 8 .=
infixl 6 .:
infixl 6 .:?
infixl 5 .!=

(.=) :: ToJSON v => String -> v -> Pair
k .= v = (k, toJSON v)

object :: [Pair] -> Value
object ps = Object (ordered (reverse ps))

-- Input is in reverse order. Keep the last occurrence of each decoded
-- key, retaining source order among the surviving members.
ordered :: [Pair] -> Object
ordered pairs =
  let go [] _ result = result
      go (p@(k,_):ps) seen result =
        if M.member k seen then go ps seen result
        else go ps (M.insert k () seen) (p:result)
  in go pairs M.empty []

(.:) :: FromJSON a => Object -> String -> Parser a
obj .: key =
  case lookup key obj of
    Nothing -> Error ("JSON key not found: " ++ show key)
    Just v  -> parseJSON v

(.:?) :: FromJSON a => Object -> String -> Parser (Maybe a)
obj .:? key =
  case lookup key obj of
    Nothing   -> Success Nothing
    Just Null -> Success Nothing
    Just v    -> fmap Just (parseJSON v)

(.!=) :: Parser (Maybe a) -> a -> Parser a
pm .!= def = do
  m <- pm
  case m of
    Nothing -> Success def
    Just x  -> Success x

withObject :: String -> (Object -> Parser a) -> Value -> Parser a
withObject _ f (Object o) = f o
withObject nm _ v = Error ("expected Object for " ++ nm ++ ", got " ++ valKind v)

withArray :: String -> (Array -> Parser a) -> Value -> Parser a
withArray _ f (Array a) = f a
withArray nm _ v = Error ("expected Array for " ++ nm ++ ", got " ++ valKind v)

withText :: String -> (String -> Parser a) -> Value -> Parser a
withText _ f (String s) = f s
withText nm _ v = Error ("expected String for " ++ nm ++ ", got " ++ valKind v)

withNumber :: String -> (Double -> Parser a) -> Value -> Parser a
withNumber _ f (Number d) = f d
withNumber _ f (ExactNumber raw) =
  if validNumber raw then f (fromDecimal raw) else Error "invalid JSON number"
withNumber nm _ v = Error ("expected Number for " ++ nm ++ ", got " ++ valKind v)

withBool :: String -> (Bool -> Parser a) -> Value -> Parser a
withBool _ f (Bool b) = f b
withBool nm _ v = Error ("expected Bool for " ++ nm ++ ", got " ++ valKind v)

valKind :: Value -> String
valKind (Object _) = "Object"
valKind (Array _)  = "Array"
valKind (String _) = "String"
valKind (Number _) = "Number"
valKind (ExactNumber _) = "Number"
valKind (Bool _)   = "Bool"
valKind Null       = "Null"

-- =========================================================================
-- ToJSON & FromJSON Typeclasses
-- =========================================================================

class ToJSON a where
  toJSON     :: a -> Value
  toJSONList :: [a] -> Value
  toJSONList xs = Array (map toJSON xs)

class FromJSON a where
  parseJSON     :: Value -> Parser a
  parseJSONList :: Value -> Parser [a]
  parseJSONList = withArray "List" (mapM parseJSON)

instance ToJSON Value where
  toJSON = id

instance FromJSON Value where
  parseJSON = Success

instance ToJSON Bool where
  toJSON = Bool

instance FromJSON Bool where
  parseJSON = withBool "Bool" Success

instance ToJSON Int where
  toJSON n = numberValue (showInt n)

instance ToJSON Integer where
  toJSON n = numberValue (showInteger n)

-- Integer destinations accept decimal integer tokens. Reject fractions
-- and overflow instead of truncating a rounded floating-point value.
parseIntegral :: Value -> Parser Integer
parseIntegral v =
  let integer raw =
        let n = strLen raw
            digits i = i == n || (C.isDigit (strAt raw i) && digits (i+1))
        in if validNumber raw && digits (if strAt raw 0 == '-' then 1 else 0)
           then Success (integerFromStr raw) else Error "expected JSON integer"
  in case v of
    Number d -> integer (strFromChars (formatJsonNumber d))
    ExactNumber raw -> integer raw
    _ -> Error "expected JSON integer"

instance FromJSON Integer where
  parseJSON = parseIntegral

instance FromJSON Int where
  parseJSON v = case parseIntegral v of
    Error msg -> Error msg
    Success n ->
      let i = fromEnum n
      in if fromInt i == n then Success i else Error "JSON integer outside Int range"

instance ToJSON Double where
  toJSON = Number

instance FromJSON Double where
  parseJSON = withNumber "Double" Success

instance ToJSON Float where
  toJSON f = Number (realToFrac f)

instance FromJSON Float where
  parseJSON = withNumber "Float" (\d -> Success (realToFrac d))

instance ToJSON Char where
  toJSON c = String [c]
  toJSONList s = String s

instance FromJSON Char where
  parseJSON = withText "Char" (\s ->
    case s of
      [c] -> Success c
      _   -> Error "expected single-character String for Char")
  parseJSONList = withText "String" Success

instance ToJSON a => ToJSON (Maybe a) where
  toJSON Nothing  = Null
  toJSON (Just x) = toJSON x

instance FromJSON a => FromJSON (Maybe a) where
  parseJSON Null = Success Nothing
  parseJSON v    = fmap Just (parseJSON v)

instance ToJSON a => ToJSON [a] where
  toJSON = toJSONList

instance FromJSON a => FromJSON [a] where
  parseJSON = parseJSONList

instance ToJSON Str where
  toJSON s = String (strToChars s)

instance FromJSON Str where
  parseJSON = withText "Str" (\s -> Success (strFromChars s))

instance (ToJSON a, ToJSON b) => ToJSON (a, b) where
  toJSON (a, b) = Array [toJSON a, toJSON b]

instance (FromJSON a, FromJSON b) => FromJSON (a, b) where
  parseJSON = withArray "Pair" (\xs ->
    case xs of
      [va, vb] -> do { a <- parseJSON va; b <- parseJSON vb; return (a, b) }
      _        -> Error "expected 2-element Array for tuple")

instance (ToJSON a, ToJSON b, ToJSON c) => ToJSON (a, b, c) where
  toJSON (a, b, c) = Array [toJSON a, toJSON b, toJSON c]

instance (FromJSON a, FromJSON b, FromJSON c) => FromJSON (a, b, c) where
  parseJSON = withArray "Triple" (\xs ->
    case xs of
      [va, vb, vc] -> do { a <- parseJSON va; b <- parseJSON vb; c <- parseJSON vc; return (a, b, c) }
      _            -> Error "expected 3-element Array for 3-tuple")

instance ToJSON a => ToJSON (M.Map String a) where
  toJSON m = Object (M.toList (M.map toJSON m))

instance FromJSON a => FromJSON (M.Map String a) where
  parseJSON = withObject "Map" (\o -> do
    pairs <- mapM (\(k, v) -> fmap (\x -> (k, x)) (parseJSON v)) o
    return (M.fromList pairs))

-- =========================================================================
-- RFC 8259 JSON Serializer (Compact & Pretty)
-- =========================================================================

hex4 :: Int -> String
hex4 n =
  let d k = let v = andI (shrI n k) 15 in if v < 10 then chr (ord '0' + v) else chr (ord 'a' + (v - 10))
  in [d 12, d 8, d 4, d 0]

escapeJsonStr :: String -> String
escapeJsonStr s =
  let escape c = case c of
        '"'  -> "\\\""
        '\\' -> "\\\\"
        '\b' -> "\\b"
        '\f' -> "\\f"
        '\n' -> "\\n"
        '\r' -> "\\r"
        '\t' -> "\\t"
        _ -> if ord c < 32 then "\\u" ++ hex4 (ord c) else [c]
  in "\"" ++ concatMap escape s ++ "\""

formatJsonNumber :: Double -> String
formatJsonNumber d
  | isNaN d || isInfinite d = "null"
  | d >= (-9007199254740992.0) && d <= 9007199254740992.0 && fromIntegral (truncate d :: Int) == d =
      show (truncate d :: Int)
  | otherwise = show d

-- Use the Double constructor only if its compact rendering is identical.
-- Never round long mantissas or parse an unbounded exponent for the DOM.
numberValue :: Str -> Value
numberValue raw =
  if strLen raw > 17 then ExactNumber raw
  else let d = fromDecimal raw
       in if abs d <= 9007199254740992.0 && strEq (strFromChars (formatJsonNumber d)) raw
          then Number d else ExactNumber raw

validNumber :: Str -> Bool
validNumber raw = numberEnd raw 0 == strLen raw

encode :: ToJSON a => a -> String
encode = render False . toJSON

encodePretty :: ToJSON a => a -> String
encodePretty = render True . toJSON

-- Each pending job either emits one value or resumes its container.
-- Keep chunks in reverse order and copy them only once at the end.
data Output = Emit Int Value | Items Int Array | Members Int Object | Comma

render :: Bool -> Value -> String
render pretty value =
  let line n = if pretty then '\n' : replicate n ' ' else []
      colon = if pretty then ": " else ":"
      after rest job jobs = if null rest then job:jobs else Comma:job:jobs
      go [] acc = concat (reverse acc)
      go (job:jobs) acc = case job of
        Comma -> go jobs (",":acc)
        Emit n v -> case v of
          Null -> go jobs ("null":acc)
          Bool b -> go jobs ((if b then "true" else "false"):acc)
          Number d -> go jobs (formatJsonNumber d:acc)
          ExactNumber raw -> go jobs ((if validNumber raw then strToChars raw else "null"):acc)
          String s -> go jobs (escapeJsonStr s:acc)
          Array xs -> if null xs then go jobs ("[]":acc)
                      else go (Items n xs:jobs) ("[":acc)
          Object ps -> if null ps then go jobs ("{}":acc)
                       else go (Members n ps:jobs) ("{":acc)
        Items n xs -> case xs of
          [] -> go jobs ("]":line n:acc)
          v:rest -> go (Emit (n+2) v:after rest (Items n rest) jobs) (line (n+2):acc)
        Members n ps -> case ps of
          [] -> go jobs ("}":line n:acc)
          (k,v):rest -> go (Emit (n+2) v:after rest (Members n rest) jobs)
                           (colon:escapeJsonStr k:line (n+2):acc)
  in go [Emit 0 value] []

-- =========================================================================
-- RFC 8259 JSON Parser (Fast Indexed Str Scanner)
-- =========================================================================

isJsonSpace :: Char -> Bool
isJsonSpace c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

hexVal :: Char -> Maybe Int
hexVal c
  | c >= '0' && c <= '9' = Just (ord c - ord '0')
  | c >= 'a' && c <= 'f' = Just (ord c - ord 'a' + 10)
  | c >= 'A' && c <= 'F' = Just (ord c - ord 'A' + 10)
  | otherwise            = Nothing

decodeValue :: String -> Either String Value
decodeValue input = parseBytes (strFromChars input)

-- Exact numeric slices share the input bytes. Keys and strings are
-- decoded into character lists.
decodeValueStr :: Str -> Either String Value
decodeValueStr bs =
  if validUTF8 bs then parseBytes bs else Left "invalid UTF-8 in JSON input"

parseStringBytes :: Str -> Int -> Either String (Str,Int)
parseStringBytes bs offset =
  let n = strLen bs
      parseHex4 i =
        if i + 4 > n then Left "truncated \\uXXXX escape"
        else case (hexVal (strAt bs i), hexVal (strAt bs (i + 1)),
                   hexVal (strAt bs (i + 2)), hexVal (strAt bs (i + 3))) of
               (Just a, Just b, Just c, Just d) ->
                 Right (orI (shlI a 12) (orI (shlI b 8) (orI (shlI c 4) d)))
               _ -> Left "invalid hex digit in \\uXXXX escape"

      parseStr i0 =
        let go start chunks =
              let i = stringEnd bs start
                  chunk = strSlice bs start (i - start)
              in if i >= n then Left "unterminated JSON string"
                 else if strAt bs i == '"' then
                   let raw = if null chunks then chunk else strConcat (reverse (chunk : chunks))
                   in Right (raw, i + 1)
                 else if strAt bs i /= '\\' then Left "unescaped control character in JSON string"
                 else if i + 1 >= n then Left "truncated escape in JSON string"
                 else case readEscape i of
                   Left msg -> Left msg
                   Right (next,c) -> go next (strFromChars [c] : chunk : chunks)
            readEscape i =
                   let e = strAt bs (i + 1)
                       escape next c = Right (next,c)
                   in case e of
                        '"'  -> escape (i + 2) '"'
                        '\\' -> escape (i + 2) '\\'
                        '/'  -> escape (i + 2) '/'
                        'b'  -> escape (i + 2) '\b'
                        'f'  -> escape (i + 2) '\f'
                        'n'  -> escape (i + 2) '\n'
                        'r'  -> escape (i + 2) '\r'
                        't'  -> escape (i + 2) '\t'
                        'u'  -> do
                          u1 <- parseHex4 (i + 2)
                          if u1 >= 55296 && u1 <= 56319 && i + 12 <= n &&
                             strAt bs (i + 6) == '\\' && strAt bs (i + 7) == 'u' then do
                            u2 <- parseHex4 (i + 8)
                            if u2 >= 56320 && u2 <= 57343 then
                              let cp = 65536 + shlI (u1 - 55296) 10 + (u2 - 56320)
                              in escape (i + 12) (chr cp)
                            else Left "invalid UTF-16 low surrogate in JSON string"
                          else if u1 >= 55296 && u1 <= 57343 then Left "unpaired UTF-16 surrogate"
                          else escape (i + 6) (chr u1)
                        _ -> Left ("invalid escape character: \\" ++ [e])
        in go (i0 + 1) []
  in parseStr offset

-- Return the first byte after a number, or a negative grammar error.
-- Both the DOM parser and the streaming fold use exactly this scanner.
numberEnd :: Str -> Int -> Int
numberEnd bs start =
  let n = strLen bs
      digit i = i < n && C.isDigit (strAt bs i)
      digits i = if digit i then digits (i+1) else i
      expEnd i =
        if i < n && (strAt bs i == 'e' || strAt bs i == 'E') then
          let j = if i+1 < n && (strAt bs (i+1) == '+' || strAt bs (i+1) == '-') then i+2 else i+1
          in if digit j then digits (j+1) else -4
        else i
      first = if start < n && strAt bs start == '-' then start+1 else start
  in if not (digit first) then -1
     else if strAt bs first == '0' && digit (first+1) then -2
     else let i = digits (first+1)
          in if i < n && strAt bs i == '.' then
               if digit (i+1) then expEnd (digits (i+2)) else -3
             else expEnd i

-- Fold one named top-level array of objects. The first callback receives
-- a decoded key and a validated raw JSON value (including string quotes).
-- The second consumes a completed row. Members arrive in source order,
-- including repeated keys. Reject duplicate occurrences of the array.
-- Unselected fields are validated without constructing their value trees.
foldObjectArray :: Str -> a -> (a -> Str -> Str -> a) -> b -> (b -> a -> b) -> Str -> Either String b
foldObjectArray name emptyRow field initial finish bs =
  foldObjectArrayAt name emptyRow (\row k raw _ -> field row k raw) initial finish bs

foldObjectArrayAt :: Str -> a -> (a -> Str -> Str -> Int -> a) -> b -> (b -> a -> b) -> Str -> Either String b
foldObjectArrayAt name emptyRow field initial finish bs =
  let n = strLen bs
      ws i = if i < n && isJsonSpace (strAt bs i) then ws (i+1) else i
      at i c = i < n && strAt bs i == c
      literal i text =
        let k = strLen text
        in if k <= n-i && strEq (strSlice bs i k) text then i+k else -1
      quoted i =
        let j = stringEnd bs (i+1)
        in if at j '"' then j+1
           else case parseStringBytes bs i of
             Left _ -> -1
             Right (_,k) -> k
      value i =
        if i >= n then -1
        else case strAt bs i of
          '"' -> quoted i
          '[' -> let j = ws (i+1) in if at j ']' then j+1 else children j False
          '{' -> let j = ws (i+1) in if at j '}' then j+1 else children j True
          'n' -> literal i "null"
          't' -> literal i "true"
          'f' -> literal i "false"
          _ -> numberEnd bs i
      children i objectMode =
        let k = if objectMode then
                  if not (at i '"') then -1
                  else let j = quoted i
                       in if j < 0 then -1
                          else let colon = ws j
                               in if at colon ':' then ws (colon+1) else -1
                else i
            e = if k < 0 then -1 else value k
        in if e < 0 then -1
           else let j = ws e
                in if at j ',' then children (ws (j+1)) objectMode
                   else if at j (if objectMode then '}' else ']') then j+1 else -1
      members i row =
        let endKey = if at i '"' then stringEnd bs (i+1) else n
            (k,j) = if at endKey '"' then (strSlice bs (i+1) (endKey-i-1),endKey+1)
                    else if at endKey '\\' then
                      case parseStringBytes bs i of
                        Left _ -> ("",n)
                        Right pair -> pair
                    else ("",n)
            colon = ws j
        in if not (at colon ':') then Left "invalid record key"
           else let start = ws (colon+1)
                    end = value start
                in if end < 0 then Left "invalid record value"
                   else let next = ws end
                            acc = field row k (strSlice bs start (end-start)) start
                        in if at next ',' then members (ws (next+1)) acc
                           else if at next '}' then Right (acc,next+1)
                           else Left "invalid record separator"
      rows i acc =
        if not (at i '{') then Left "expected object in array"
        else let j = ws (i+1)
             in case (if at j '}' then Right (emptyRow,j+1) else members j emptyRow) of
               Left msg -> Left msg
               Right (row,k) ->
                 let end = ws k
                     total = finish acc row
                 in if at end ',' then rows (ws (end+1)) total
                    else if at end ']' then Right (total,end+1)
                    else Left "invalid array separator"
      root i seen acc =
        if not (at i '"') then Left "expected JSON object key"
        else case parseStringBytes bs i of
          Left msg -> Left msg
          Right (k,j) ->
            let colon = ws j
                selected = strEq k name
            in if not (at colon ':') then Left "expected colon"
               else let start = ws (colon+1)
                        step = if selected then
                                 if seen || not (at start '[') then Left "expected unique array"
                                 else let a = ws (start+1)
                                      in if at a ']' then Right (acc,a+1) else rows a acc
                               else let end = value start
                                    in if end < 0 then Left "invalid JSON value" else Right (acc,end)
                    in case step of
                      Left msg -> Left msg
                      Right (result,end) ->
                        let j1 = ws end
                            found = seen || selected
                        in if at j1 ',' then root (ws (j1+1)) found result
                           else if not (at j1 '}') || ws (j1+1) /= n then Left "invalid JSON object"
                           else if found then Right result else Left "missing array"
      start = ws 0
  in if not (validUTF8 bs) then Left "invalid UTF-8 in JSON input"
     else if not (at start '{') then Left "expected JSON object"
     else root (ws (start+1)) False initial

-- The plan consists of (start, length, column) triples in byte offsets
-- relative to the first object. -1 means a variable string to validate.
-- Every intervening byte remains part of the validated literal template.
columnScan :: Str -> Str -> Str -> Str
columnScan = _primitive "fast.jsonColumns"

columnRead :: Str -> Int -> Int -> Int
columnRead = _primitive "fast.binaryRead"

columnWrite :: Str -> Int -> Int -> Int -> Str
columnWrite = _primitive "fast.binaryWrite"

columnPlan :: [(Int,Int,Int)] -> Str
columnPlan slots =
  let go [] _ b = b
      go ((off,len,col):rest) i b =
        let a = columnWrite b i 8 off
            c = columnWrite a (i+8) 8 len
        in go rest (i+24) (columnWrite c (i+16) 8 col)
  in go slots 0 (primStrAlloc (24*length slots))

-- Find the first object boundary without making any grammar assumption
-- about the rest of the array. The ordinary parser checks both fragments.
firstObject :: Str -> Maybe (Int,Int)
firstObject s =
  let n = strLen s
      ws i = if i < n && isJsonSpace (strAt s i) then ws (i+1) else i
      at i c = i < n && strAt s i == c
      after i c = if at i c then ws (i+1) else n
      close start i depth =
        if i >= n then Nothing
        else case strAt s i of
          '"' -> case parseStringBytes s i of
            Left _ -> Nothing
            Right (_,j) -> close start j depth
          '{' -> close start (i+1) (depth+1)
          '}' -> if depth == 1 then Just (start,i+1) else close start (i+1) (depth-1)
          _ -> close start (i+1) depth
      key = after (ws 0) '{'
  in if not (at key '"') then Nothing
     else case parseStringBytes s key of
       Left _ -> Nothing
       Right (_,j) ->
         let begin = after (after j ':') '['
         in if at begin '{' then close begin (begin+1) 1 else Nothing

columnIndex :: [Str] -> Str -> Int
columnIndex names key =
  let find [] _ = -1
      find (k:ks) i = if strEq k key then i else find ks (i+1)
  in find names 0

-- The first row supplies the grammar, including the complete set of
-- selected keys. Decline repeated/missing columns and irregular layouts.
regularColumns :: Str -> [Str] -> Str -> Maybe (Int,[Double])
regularColumns key names s =
  case firstObject s of
    Nothing -> Nothing
    Just (start,end) ->
      let sample = strAppend (strSlice s 0 end) "]}"
          mark (mask,slots) k value pos =
            let col = columnIndex names k
                tag = strAt value 0
                push index = (pos-start,strLen value,index):slots
            in if col < 0 then (mask,if tag == '"' then push (-1) else slots)
               else if (tag /= '-' && (tag < '0' || tag > '9')) || andI mask (shlI 1 col) /= 0
               then (-1,slots)
               else (orI mask (shlI 1 col),push col)
          count = length names
          blank = (0,[])
          validTail offset =
            let shell = strAppend (strSlice s 0 start) (strSlice s (start+offset) (strLen s-start-offset))
            in case foldObjectArray key () (\_ _ _ -> ()) 0 (\n _ -> n+1) shell of
                 Right 0 -> True
                 _ -> False
      in case foldObjectArrayAt key blank mark blank (\_ row -> row) sample of
        Right (mask,slots) | mask == shlI 1 count - 1 && length slots <= 32 ->
          let plan = columnPlan (reverse slots)
              result = columnScan plan (strSlice s start (end-start)) (strSlice s start (strLen s-start))
          in if strLen result /= 16+8*count then Nothing
             else if not (validTail (columnRead result 0 8)) then Nothing
             else Just (columnRead result 8 8,
                        map (\i -> f64FromBits (columnRead result (16+8*i) 8)) [0..count-1])
        _ -> Nothing

-- Sum numeric fields left-to-right. Arbitrary member order and escaped
-- keys are supported. Repeated members use their last value, like Object.
sumObjectColumns :: Str -> [Str] -> Str -> Either String (Int,[Double])
sumObjectColumns key names s =
  let general () =
        let field row k value = if columnIndex names k < 0 then row else (k,value):row
            add _ _ Nothing = Nothing
            add row (name,total) (Just rest) =
              case lookup name row of
                Nothing -> Nothing
                Just v ->
                  let c = strAt v 0
                  in if c == '-' || (c >= '0' && c <= '9')
                     then Just ((total + fromDecimal v):rest) else Nothing
            finish Nothing _ = Nothing
            finish (Just (n,totals)) row =
              case foldr (add row) (Just []) (zip names totals) of
                Just xs -> Just (n+1,xs)
                Nothing -> Nothing
            initial = Just (0,map (\_ -> 0.0) names)
        in case foldObjectArray key [] field initial finish s of
             Left msg -> Left msg
             Right Nothing -> Left "missing or non-numeric column"
             Right (Just result) -> Right result
  in if null names || length names > 16 then general ()
     else case regularColumns key names s of
       Just answer -> Right answer
       Nothing -> general ()

-- Only an opening delimiter can accept an immediate close. After a
-- comma the machine requires another value or a quoted member name.
data Frame = InArray Array | InObject String Object
data Input = NeedValue | NeedKey Object | Complete Value

parseBytes :: Str -> Either String Value
parseBytes bs =
  let n = strLen bs
      ws i = if i < n && isJsonSpace (strAt bs i) then ws (i+1) else i
      at i c = i < n && strAt bs i == c
      failAt msg i = Left (msg ++ show i)
      literal i lit v =
        let len = strLen lit
        in if len <= n-i && strEq (strSlice bs i len) lit then Right (v,i+len)
           else failAt "invalid JSON literal at offset " i
      scalar i = case strAt bs i of
        '"' -> case parseStringBytes bs i of
          Left msg -> Left msg
          Right (s,j) -> Right (String (strToChars s),j)
        't' -> literal i "true" (Bool True)
        'f' -> literal i "false" (Bool False)
        'n' -> literal i "null" Null
        _ -> case numberEnd bs i of
          -1 -> Left "invalid JSON number"
          -2 -> Left "leading zero not allowed in JSON number"
          -3 -> Left "expected digit after '.' in JSON number"
          -4 -> Left "expected digit in exponent"
          j -> Right (numberValue (strSlice bs i (j-i)),j)
      go offset state stack =
        let i = ws offset
        in case state of
          NeedValue ->
            if i >= n then Left "unexpected end of JSON input"
            else if at i '[' then
              let j = ws (i+1)
              in if at j ']' then go (j+1) (Complete (Array [])) stack
                 else go j NeedValue (InArray []:stack)
            else if at i '{' then
              let j = ws (i+1)
              in if at j '}' then go (j+1) (Complete (Object [])) stack
                 else go j (NeedKey []) stack
            else case scalar i of
              Left msg -> Left msg
              Right (v,j) -> go j (Complete v) stack
          NeedKey pairs ->
            if not (at i '"') then failAt "expected JSON object key at offset " i
            else case parseStringBytes bs i of
              Left msg -> Left msg
              Right (key,end) ->
                let j = ws end
                in if at j ':' then go (j+1) NeedValue (InObject (strToChars key) pairs:stack)
                   else failAt "expected ':' after JSON key at offset " j
          Complete v -> case stack of
            [] -> if i == n then Right v else failAt "trailing characters after JSON value at offset " i
            frame:rest -> case frame of
              InArray xs ->
                if at i ']' then go (i+1) (Complete (Array (reverse (v:xs)))) rest
                else if at i ',' then go (i+1) NeedValue (InArray (v:xs):rest)
                else failAt "expected ',' or ']' in JSON array at offset " i
              InObject key ps ->
                let pairs = (key,v):ps
                in if at i '}' then go (i+1) (Complete (Object (ordered pairs))) rest
                   else if at i ',' then go (i+1) (NeedKey pairs) rest
                   else failAt "expected ',' or '}' in JSON object at offset " i
  in go 0 NeedValue []

eitherDecodeStr :: FromJSON a => Str -> Either String a
eitherDecodeStr s = do
  v <- decodeValueStr s
  parseEither parseJSON v

eitherDecode :: FromJSON a => String -> Either String a
eitherDecode s = do
  v <- decodeValue s
  parseEither parseJSON v

decode :: FromJSON a => String -> Maybe a
decode s =
  case eitherDecode s of
    Left _  -> Nothing
    Right a -> Just a

-- A bounded flat-object codec for HTTP services. Decimal lexemes remain
-- exact and duplicate keys (including escaped aliases) are rejected.
data Scalar = Literal String | Numeric Str | Flag Bool | Missing deriving (Eq)

decodeRecord :: Str -> Either String [(String,Scalar)]
decodeRecord bs =
  let n = strLen bs
      at i c = i < n && strAt bs i == c
      skip i = if i < n && isJsonSpace (strAt bs i) then skip (i+1) else i
      quoted i = if not (at i '"') then Left "expected string" else
        case parseStringBytes bs i of
          Right (text,j) -> if validUTF8 text then Right (strToChars text,j) else Left "bad UTF-8"
          Left e -> Left e
      readField i =
        if i >= n then Left "missing value"
        else if at i '"' then case quoted i of
          Right (s,j) -> Right (Literal s,j)
          Left e -> Left e
        else if i+4 <= n && strSlice bs i 4 == "null" then Right (Missing,i+4)
        else if i+4 <= n && strSlice bs i 4 == "true" then Right (Flag True,i+4)
        else if i+5 <= n && strSlice bs i 5 == "false" then Right (Flag False,i+5)
        else let j = numberEnd bs i
             in if j <= i then Left "invalid scalar" else Right (Numeric (strSlice bs i (j-i)),j)
      finish i acc = if skip i == n then Right (reverse acc) else Left "trailing input"
      go i count acc = if count >= 128 then Left "too many fields" else case quoted i of
        Left e -> Left e
        Right (name,j) ->
          let colon = skip j
          in if not (at colon ':') || any (\(key,_) -> name == key) acc then Left "invalid key"
          else case readField (skip (colon+1)) of
            Left e -> Left e
            Right (field,k) ->
              let pos = skip k
                  fields = (name,field):acc
              in if at pos ',' then go (skip (pos+1)) (count+1) fields
                 else if at pos '}' then finish (pos+1) fields else Left "invalid separator"
      start = skip 0
      first = skip (start+1)
  in if not (validUTF8 bs && at start '{') then Left "invalid object"
     else if at first '}' then finish (first+1) [] else go first 0 []

encodeRecord :: [(String,Scalar)] -> Maybe String
encodeRecord fields =
  let quote text =
        let escape c = case c of
              '"' -> "\\\""
              '\\' -> "\\\\"
              _ -> if ord c < 32 then "\\u" ++ hex4 (ord c) else [c]
        in "\"" ++ concatMap escape text ++ "\""
      render (Literal text) = quote text
      render (Flag True) = "true"
      render (Flag False) = "false"
      render Missing = "null"
      render (Numeric raw) = strToChars raw
      field (key,v) = quote key ++ ":" ++ render v
      wire = "{" ++ L.intercalate "," (map field fields) ++ "}"
  in case decodeRecord (strFromChars wire) of
    Right checked -> if checked == fields then Just wire else Nothing
    Left _ -> Nothing
