module Text.ParserCombinators.Parsec
  ( SourcePos(..)
  , ParseError(..)
  , Parser
  , parse
  , runParser
  , parseTest
  , getPosition
  , satisfy
  , char
  , string
  , anyChar
  , oneOf
  , noneOf
  , eof
  , try
  , rec
  , (<|>)
  , (<?>)
  , lookAhead
  , notFollowedBy
  , unexpected
  , parserFail
  , many
  , many1
  , skipMany
  , skipMany1
  , sepBy
  , sepBy1
  , endBy
  , endBy1
  , sepEndBy
  , sepEndBy1
  , between
  , option
  , optionMaybe
  , optional
  , choice
  , count
  , chainl
  , chainl1
  , chainr
  , chainr1
  , manyTill
  , digit
  , hexDigit
  , octDigit
  , letter
  , alphaNum
  , upper
  , lower
  , space
  , spaces
  , newline
  , tab
  , natural
  , integer
  , float
  , lexeme
  , symbol
  , parens
  , braces
  , brackets
  , commaSep
  , commaSep1
  , stringLiteral
  ) where

import FastPrelude hiding (many)
import qualified Data.Char as C
import qualified Data.List as L

infix 0 <?>

data SourcePos = SourcePos
  { sourceName   :: String
  , sourceLine   :: Int
  , sourceColumn :: Int
  } deriving (Eq, Ord)

instance Show SourcePos where
  show (SourcePos nm ln col) =
    (if null nm then "" else nm ++ ":") ++ show ln ++ ":" ++ show col

data ParseError = ParseError
  { errorPos      :: SourcePos
  , errorMessages :: [String]
  } deriving (Eq)

instance Show ParseError where
  show (ParseError pos msgs) =
    show pos ++ ": parse error: " ++
    (if null msgs then "unexpected input" else L.intercalate "; " (L.nub msgs))

data PState = PState String Str Int Int Int Int

data PResult a
  = POk a PState Bool
  | PErr ParseError Bool

-- Zero-allocation Rank-2 CPS Parser (matches upstream Parsec 3; allows Parser (a -> b)).
newtype Parser a = Parser
  { unParser :: forall r. PState
             -> (a -> PState -> Bool -> r)
             -> (ParseError -> Bool -> r)
             -> r
  }

-- Breaks CPS continuation nesting for recursive value parsers (e.g. parenthesized expressions).
rec :: Parser a -> Parser a
rec (Parser p) = Parser (\st ok err ->
  case p st POk PErr of
    POk a st1 c -> ok a st1 c
    PErr e c    -> err e c)

statePos :: PState -> SourcePos
statePos (PState nm _ _ _ ln col) = SourcePos nm ln col

advancePos :: Char -> Int -> Int -> (Int, Int)
advancePos '\n' ln _   = (ln + 1, 1)
advancePos '\t' ln col = (ln, col + 8 - ((col - 1) `rem` 8))
advancePos _    ln col = (ln, col + 1)

mergeErr :: ParseError -> ParseError -> ParseError
mergeErr e1@(ParseError p1 m1) e2@(ParseError p2 m2) =
  case compare p1 p2 of
    GT -> e1
    LT -> e2
    EQ -> ParseError p1 (m1 ++ m2)

runParser :: Parser a -> String -> String -> Either ParseError a
runParser (Parser p) name input =
  let bs = strFromChars input
      st0 = PState name bs 0 (strLen bs) 1 1
  in p st0 (\a _ _ -> Right a) (\err _ -> Left err)

parse :: Parser a -> String -> String -> Either ParseError a
parse = runParser

parseTest :: Show a => Parser a -> String -> IO ()
parseTest p input =
  case parse p "<input>" input of
    Left err -> putStrLn (show err)
    Right v  -> print v

instance Functor Parser where
  fmap f (Parser p) = Parser (\st ok err ->
    p st (\a st1 c -> ok (f a) st1 c) err)

instance Applicative Parser where
  pure a = Parser (\st ok _ -> ok a st False)
  Parser pf <*> Parser px = Parser (\st ok err ->
    pf st (\f st1 c1 ->
      px st1 (\x st2 c2 -> ok (f x) st2 (c1 || c2))
             (\e c2 -> err e (c1 || c2)))
       err)
  Parser p1 *> Parser p2 = Parser (\st ok err ->
    case p1 st (\_ st1 c1 -> POk () st1 c1) PErr of
      POk () st1 c1 ->
        p2 st1 (\b st2 c2 -> ok b st2 (c1 || c2))
               (\e c2 -> err e (c1 || c2))
      PErr e c1 -> err e c1)
  Parser p1 <* Parser p2 = Parser (\st ok err ->
    p1 st (\a st1 c1 ->
      case p2 st1 (\_ st2 c2 -> POk () st2 c2) PErr of
        POk () st2 c2 -> ok a st2 (c1 || c2)
        PErr e c2     -> err e (c1 || c2))
      err)

instance Alternative Parser where
  empty = Parser (\st _ err -> err (ParseError (statePos st) []) False)
  Parser p1 <|> Parser p2 = Parser (\st ok err ->
    p1 st ok (\e1 c1 ->
      if c1 then err e1 True
      else p2 st ok (\e2 c2 ->
             if c2 then err e2 True
             else err (mergeErr e1 e2) False)))

instance Monad Parser where
  Parser p >>= k = Parser (\st ok err ->
    p st (\a st1 c1 ->
      unParser (k a) st1
        (\b st2 c2 -> ok b st2 (c1 || c2))
        (\e c2 -> err e (c1 || c2)))
      err)
  p1 >> p2 = p1 *> p2

instance MonadFail Parser where
  fail msg = parserFail msg

parserFail :: String -> Parser a
parserFail msg = Parser (\st _ err -> err (ParseError (statePos st) [msg]) False)

unexpected :: String -> Parser a
unexpected msg = parserFail ("unexpected " ++ msg)

getPosition :: Parser SourcePos
getPosition = Parser (\st ok _ -> ok (statePos st) st False)

(<?>) :: Parser a -> String -> Parser a
Parser p <?> label = Parser (\st ok err ->
  p st ok (\e@(ParseError pos _) c ->
    if c then err e True
    else err (ParseError pos ["expected " ++ label]) False))

try :: Parser a -> Parser a
try (Parser p) = Parser (\st ok err ->
  p st ok (\e _ -> err e False))

lookAhead :: Parser a -> Parser a
lookAhead (Parser p) = Parser (\st ok err ->
  p st (\a _ _ -> ok a st False) err)

notFollowedBy :: Show a => Parser a -> Parser ()
notFollowedBy p = try ((try p >>= \x -> unexpected (show x)) <|> pure ())

satisfy :: (Char -> Bool) -> Parser Char
satisfy predC = Parser (\st@(PState nm bs i n ln col) ok err ->
  if i >= n then err (ParseError (statePos st) ["unexpected end of input"]) False
  else
    let c = strAt bs i
    in if predC c then
         let (ln1, col1) = advancePos c ln col
         in ok c (PState nm bs (i + 1) n ln1 col1) True
       else err (ParseError (statePos st) ["unexpected " ++ show c]) False)

anyChar :: Parser Char
anyChar = satisfy (\_ -> True) <?> "any character"

char :: Char -> Parser Char
char c = satisfy (== c) <?> show c

oneOf :: [Char] -> Parser Char
oneOf cs = satisfy (\c -> elem c cs)

noneOf :: [Char] -> Parser Char
noneOf cs = satisfy (\c -> not (elem c cs))

string :: String -> Parser String
string target = Parser (\st@(PState nm bs i n ln col) ok err ->
  let ts = strFromChars target
      tn = strLen ts
      go k l c =
        if k >= tn then ok target (PState nm bs (i + tn) n l c) (tn > 0)
        else if i + k >= n || strAt bs (i + k) /= strAt ts k then
          err (ParseError (statePos st) ["expected " ++ show target]) False
        else
          let (l1, c1) = advancePos (strAt ts k) l c
          in go (k + 1) l1 c1
  in go 0 ln col)

eof :: Parser ()
eof = Parser (\st@(PState _ _ i n _ _) ok err ->
  if i >= n then ok () st False
  else err (ParseError (statePos st) ["expected end of input"]) False)

many :: Parser a -> Parser [a]
many p = Parser (\st0 ok err ->
  let go st cAcc acc =
        case unParser p st POk PErr of
          POk a st1 c ->
            if c then go st1 True (a : acc)
            else err (ParseError (statePos st) ["many: combinator applied to parser that accepts empty string"]) cAcc
          PErr e c ->
            if c then err e True
            else ok (reverse acc) st cAcc
  in go st0 False [])

many1 :: Parser a -> Parser [a]
many1 p = do
  x <- p
  xs <- many p
  return (x : xs)

skipMany :: Parser a -> Parser ()
skipMany p = do { _ <- many p; return () }

skipMany1 :: Parser a -> Parser ()
skipMany1 p = do { _ <- p; skipMany p }

option :: a -> Parser a -> Parser a
option def p = p <|> pure def

optionMaybe :: Parser a -> Parser (Maybe a)
optionMaybe p = option Nothing (fmap Just p)

optional :: Parser a -> Parser ()
optional p = do { _ <- p; return () } <|> pure ()

between :: Parser open -> Parser close -> Parser a -> Parser a
between open close p = Parser (\st0 ok err ->
  case unParser open st0 POk PErr of
    PErr e c1 -> err e c1
    POk _ st1 c1 ->
      case unParser p st1 POk PErr of
        PErr e c2 -> err e (c1 || c2)
        POk x st2 c2 ->
          case unParser close st2 POk PErr of
            PErr e c3 -> err e (c1 || c2 || c3)
            POk _ st3 c3 -> ok x st3 (c1 || c2 || c3))

sepBy1 :: Parser a -> Parser sep -> Parser [a]
sepBy1 p sep = Parser (\st0 ok err ->
  let loop st cAcc acc =
        case unParser sep st POk PErr of
          POk _ st1 c1 ->
            case unParser p st1 POk PErr of
              POk x st2 c2 -> loop st2 (cAcc || c1 || c2) (x : acc)
              PErr e c2    -> err e (cAcc || c1 || c2)
          PErr e c1 ->
            if c1 then err e True
            else ok (reverse acc) st cAcc
  in case unParser p st0 POk PErr of
       POk x st1 c1 -> loop st1 c1 [x]
       PErr e c1    -> err e c1)

sepBy :: Parser a -> Parser sep -> Parser [a]
sepBy p sep = sepBy1 p sep <|> pure []

endBy1 :: Parser a -> Parser sep -> Parser [a]
endBy1 p sep = many1 (do { x <- p; _ <- sep; return x })

endBy :: Parser a -> Parser sep -> Parser [a]
endBy p sep = many (do { x <- p; _ <- sep; return x })

sepEndBy1 :: Parser a -> Parser sep -> Parser [a]
sepEndBy1 p sep = Parser (\st0 ok err ->
  let loop st cAcc acc =
        case unParser sep st POk PErr of
          POk _ st1 c1 ->
            case unParser p st1 POk PErr of
              POk x st2 c2 -> loop st2 (cAcc || c1 || c2) (x : acc)
              PErr e c2 ->
                if c2 then err e True
                else ok (reverse acc) st1 (cAcc || c1)
          PErr e c1 ->
            if c1 then err e True
            else ok (reverse acc) st cAcc
  in case unParser p st0 POk PErr of
       POk x st1 c1 -> loop st1 c1 [x]
       PErr e c1    -> err e c1)

sepEndBy :: Parser a -> Parser sep -> Parser [a]
sepEndBy p sep = sepEndBy1 p sep <|> pure []

choice :: [Parser a] -> Parser a
choice = foldr (<|>) empty

count :: Int -> Parser a -> Parser [a]
count n0 p = Parser (\st0 ok err ->
  let go k st cAcc acc =
        if k <= 0 then ok (reverse acc) st cAcc
        else case unParser p st POk PErr of
               POk x st1 c1 -> go (k - 1) st1 (cAcc || c1) (x : acc)
               PErr e c1    -> err e (cAcc || c1)
  in go n0 st0 False [])

chainl1 :: Parser a -> Parser (a -> a -> a) -> Parser a
chainl1 p op = Parser (\st0 ok err ->
  let loop a st cAcc =
        unParser op st
          (\f st1 c1 ->
            case unParser p st1 POk PErr of
              POk b st2 c2 -> loop (f a b) st2 (cAcc || c1 || c2)
              PErr e c2    -> PErr e (cAcc || c1 || c2))
          (\e c1 ->
            if c1 then PErr e True
            else POk a st cAcc)
  in case unParser p st0 POk PErr of
       PErr e c1 -> err e c1
       POk a st1 c1 ->
         case loop a st1 c1 of
           POk res st2 c2 -> ok res st2 c2
           PErr e c2      -> err e c2)

chainl :: Parser a -> Parser (a -> a -> a) -> a -> Parser a
chainl p op x = chainl1 p op <|> pure x

chainr1 :: Parser a -> Parser (a -> a -> a) -> Parser a
chainr1 p op = Parser (\st0 ok err ->
  unParser p st0
    (\x st1 c1 ->
      unParser op st1
        (\f st2 c2 ->
          case unParser (chainr1 p op) st2 POk PErr of
            POk y st3 c3 -> ok (f x y) st3 (c1 || c2 || c3)
            PErr e c3    -> err e (c1 || c2 || c3))
        (\e c2 ->
          if c2 then err e True
          else ok x st1 c1))
    err)

chainr :: Parser a -> Parser (a -> a -> a) -> a -> Parser a
chainr p op x = chainr1 p op <|> pure x

manyTill :: Parser a -> Parser end -> Parser [a]
manyTill p end = Parser (\st0 ok err ->
  let go st cAcc acc =
        case unParser end st POk PErr of
          POk _ st1 c1 -> ok (reverse acc) st1 (cAcc || c1)
          PErr e c1 ->
            if c1 then err e True
            else case unParser p st POk PErr of
                   POk x st2 c2 -> go st2 (cAcc || c2) (x : acc)
                   PErr e2 c2   -> err e2 (cAcc || c2)
  in go st0 False [])

-- Character & Lexeme Helpers

digit :: Parser Char
digit = satisfy C.isDigit <?> "digit"

hexDigit :: Parser Char
hexDigit = satisfy C.isHexDigit <?> "hex digit"

octDigit :: Parser Char
octDigit = satisfy C.isOctDigit <?> "octal digit"

letter :: Parser Char
letter = satisfy C.isAlpha <?> "letter"

alphaNum :: Parser Char
alphaNum = satisfy C.isAlphaNum <?> "letter or digit"

upper :: Parser Char
upper = satisfy C.isUpper <?> "uppercase letter"

lower :: Parser Char
lower = satisfy C.isLower <?> "lowercase letter"

space :: Parser Char
space = satisfy C.isSpace <?> "whitespace"

spaces :: Parser ()
spaces = skipMany space

newline :: Parser Char
newline = char '\n' <?> "newline"

tab :: Parser Char
tab = char '\t' <?> "tab"

lexeme :: Parser a -> Parser a
lexeme p = Parser (\st0 ok err ->
  case unParser p st0 POk PErr of
    PErr e c1 -> err e c1
    POk x st1 c1 ->
      case unParser spaces st1 POk PErr of
        POk _ st2 c2 -> ok x st2 (c1 || c2)
        PErr e c2    -> err e (c1 || c2))

symbol :: String -> Parser String
symbol s = lexeme (string s)

natural :: Parser Integer
natural = lexeme (do
  ds <- many1 digit
  return (foldl (\acc c -> acc * 10 + fromInt (ord c - ord '0')) 0 ds)) <?> "natural number"

integer :: Parser Integer
integer = lexeme (do
  neg <- option False ((char '-' >> pure True) <|> (char '+' >> pure False))
  n <- natural
  return (if neg then negate n else n)) <?> "integer"

float :: Parser Double
float = lexeme (do
  signStr <- option "" ((char '-' >> pure "-") <|> (char '+' >> pure ""))
  intPart <- many1 digit
  fracPart <- option "" (do { _ <- char '.'; ds <- many1 digit; return ('.' : ds) })
  expPart <- option "" (do
    e <- oneOf "eE"
    es <- option "" ((char '-' >> pure "-") <|> (char '+' >> pure "+"))
    ds <- many1 digit
    return (e : es ++ ds))
  let s = signStr ++ intPart ++ fracPart ++ expPart
  return (fromDecimal (strFromChars s))) <?> "floating-point number"

parens :: Parser a -> Parser a
parens p = between (symbol "(") (symbol ")") (rec p)

braces :: Parser a -> Parser a
braces p = between (symbol "{") (symbol "}") (rec p)

brackets :: Parser a -> Parser a
brackets p = between (symbol "[") (symbol "]") (rec p)

commaSep :: Parser a -> Parser [a]
commaSep p = sepBy p (symbol ",")

commaSep1 :: Parser a -> Parser [a]
commaSep1 p = sepBy1 p (symbol ",")

stringLiteral :: Parser String
stringLiteral = lexeme (between (char '"') (char '"') (many strChar)) <?> "string literal"
  where
    strChar =
      (char '\\' >> escChar) <|> satisfy (\c -> c /= '"' && c /= '\\')
    escChar = do
      c <- anyChar
      case c of
        'n'  -> pure '\n'
        'r'  -> pure '\r'
        't'  -> pure '\t'
        '\\' -> pure '\\'
        '"'  -> pure '"'
        '\'' -> pure '\''
        '0'  -> pure '\0'
        _    -> pure c
