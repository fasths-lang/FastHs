module Data.Char
  ( Char
  , GeneralCategory(..)
  , generalCategory
  , isControl
  , isSpace
  , isLower
  , isUpper
  , isAlpha
  , isAlphaNum
  , isPrint
  , isDigit
  , isOctDigit
  , isHexDigit
  , isLetter
  , isMark
  , isNumber
  , isPunctuation
  , isSymbol
  , isSeparator
  , isAscii
  , isLatin1
  , isAsciiUpper
  , isAsciiLower
  , toUpper
  , toLower
  , toTitle
  , digitToInt
  , intToDigit
  , ord
  , chr
  , showLitChar
  , lexLitChar
  , readLitChar
  ) where

import FastPrelude hiding (isSpace, isLower, isUpper, isAlpha, isAlphaNum)
import qualified FastPrelude as FP

data GeneralCategory
  = UppercaseLetter
  | LowercaseLetter
  | TitlecaseLetter
  | ModifierLetter
  | OtherLetter
  | NonSpacingMark
  | SpacingCombiningMark
  | EnclosingMark
  | DecimalNumber
  | LetterNumber
  | OtherNumber
  | ConnectorPunctuation
  | DashPunctuation
  | OpenPunctuation
  | ClosePunctuation
  | InitialQuote
  | FinalQuote
  | OtherPunctuation
  | MathSymbol
  | CurrencySymbol
  | ModifierSymbol
  | OtherSymbol
  | Space
  | LineSeparator
  | ParagraphSeparator
  | Control
  | Format
  | Surrogate
  | PrivateUse
  | NotAssigned
  deriving (Eq, Ord, Enum, Bounded, Show, Read)

generalCategory :: Char -> GeneralCategory
generalCategory c =
  let n = ord c
  in if n < 32 || (n >= 127 && n <= 159) then Control
     else if n == 32 || n == 0xA0 || n == 0x1680 || (n >= 0x2000 && n <= 0x200A) || n == 0x202F || n == 0x205F || n == 0x3000 then Space
     else if n == 0x2028 then LineSeparator
     else if n == 0x2029 then ParagraphSeparator
     else if n >= 0xD800 && n <= 0xDFFF then Surrogate
     else if (n >= 0xE000 && n <= 0xF8FF) || (n >= 0xF0000 && n <= 0xFFFFD) || (n >= 0x100000 && n <= 0x10FFFD) then PrivateUse
     else if n >= 48 && n <= 57 then DecimalNumber
     else if (n >= 65 && n <= 90) || (n >= 0xC0 && n <= 0xD6) || (n >= 0xD8 && n <= 0xDE) ||
             (n >= 0x100 && n <= 0x17E && rem n 2 == 0) ||
             (n >= 0x391 && n <= 0x3A1) || (n >= 0x3A3 && n <= 0x3AB) ||
             (n >= 0x400 && n <= 0x42F) then UppercaseLetter
     else if (n >= 97 && n <= 122) || (n >= 0xDF && n <= 0xF6) || (n >= 0xF8 && n <= 0xFF) ||
             (n >= 0x100 && n <= 0x17F && rem n 2 == 1) ||
             (n >= 0x3B1 && n <= 0x3C9) || (n >= 0x430 && n <= 0x45F) then LowercaseLetter
     else if (n >= 0x3040 && n <= 0x30FF) || (n >= 0x4E00 && n <= 0x9FFF) || (n >= 0xAC00 && n <= 0xD7AF) then OtherLetter
     else if n >= 0x300 && n <= 0x36F then NonSpacingMark
     else if n == 95 then ConnectorPunctuation
     else if n == 45 || n == 0x2013 || n == 0x2014 then DashPunctuation
     else if n == 40 || n == 91 || n == 123 then OpenPunctuation
     else if n == 41 || n == 93 || n == 125 then ClosePunctuation
     else if n == 0xAB || n == 0x2018 || n == 0x201C then InitialQuote
     else if n == 0xBB || n == 0x2019 || n == 0x201D then FinalQuote
     else if n == 36 || n == 0xA2 || n == 0xA3 || n == 0xA4 || n == 0xA5 || n == 0x20AC then CurrencySymbol
     else if n == 43 || n == 60 || n == 61 || n == 62 || n == 124 || n == 126 ||
             n == 0xAC || n == 0xB1 || n == 0xD7 || n == 0xF7 ||
             (n >= 0x2190 && n <= 0x22FF) then MathSymbol
     else if n == 94 || n == 96 || n == 0xA8 || n == 0xAF || n == 0xB4 || n == 0xB8 then ModifierSymbol
     else if n == 33 || n == 34 || n == 35 || n == 37 || n == 38 || n == 39 ||
             n == 42 || n == 44 || n == 46 || n == 47 || n == 58 || n == 59 ||
             n == 63 || n == 64 || n == 92 || n == 0xA1 || n == 0xB7 || n == 0xBF ||
             (n >= 0x2010 && n <= 0x2027) || (n >= 0x3001 && n <= 0x3003) then OtherPunctuation
     else if n == 0xB2 || n == 0xB3 || n == 0xB9 || (n >= 0xBC && n <= 0xBE) then OtherNumber
     else if n >= 0x2300 && n <= 0x27BF then OtherSymbol
     else if n < 0x110000 then OtherSymbol
     else NotAssigned

isControl :: Char -> Bool
isControl c = generalCategory c == Control

isSpace :: Char -> Bool
isSpace c =
  let n = ord c
  in n == 32 || (n >= 9 && n <= 13) || n == 0xA0 ||
     let gc = generalCategory c
     in gc == Space || gc == LineSeparator || gc == ParagraphSeparator

isLower :: Char -> Bool
isLower c = generalCategory c == LowercaseLetter

isUpper :: Char -> Bool
isUpper c =
  let gc = generalCategory c
  in gc == UppercaseLetter || gc == TitlecaseLetter

isLetter :: Char -> Bool
isLetter c =
  case generalCategory c of
    UppercaseLetter -> True
    LowercaseLetter -> True
    TitlecaseLetter -> True
    ModifierLetter  -> True
    OtherLetter     -> True
    _               -> False

isAlpha :: Char -> Bool
isAlpha = isLetter

isMark :: Char -> Bool
isMark c =
  case generalCategory c of
    NonSpacingMark       -> True
    SpacingCombiningMark -> True
    EnclosingMark        -> True
    _                    -> False

isNumber :: Char -> Bool
isNumber c =
  case generalCategory c of
    DecimalNumber -> True
    LetterNumber  -> True
    OtherNumber   -> True
    _             -> False

isAlphaNum :: Char -> Bool
isAlphaNum c = isAlpha c || isNumber c

isSeparator :: Char -> Bool
isSeparator c =
  case generalCategory c of
    Space              -> True
    LineSeparator      -> True
    ParagraphSeparator -> True
    _                  -> False

isPunctuation :: Char -> Bool
isPunctuation c =
  case generalCategory c of
    ConnectorPunctuation -> True
    DashPunctuation      -> True
    OpenPunctuation      -> True
    ClosePunctuation     -> True
    InitialQuote         -> True
    FinalQuote           -> True
    OtherPunctuation     -> True
    _                    -> False

isSymbol :: Char -> Bool
isSymbol c =
  case generalCategory c of
    MathSymbol     -> True
    CurrencySymbol -> True
    ModifierSymbol -> True
    OtherSymbol    -> True
    _              -> False

isPrint :: Char -> Bool
isPrint c =
  case generalCategory c of
    Control            -> False
    Format             -> False
    Surrogate          -> False
    PrivateUse         -> False
    NotAssigned        -> False
    LineSeparator      -> False
    ParagraphSeparator -> False
    _                  -> True

isOctDigit :: Char -> Bool
isOctDigit c = c >= '0' && c <= '7'

isHexDigit :: Char -> Bool
isHexDigit c = isDigit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

isAscii :: Char -> Bool
isAscii c = ord c < 128

isLatin1 :: Char -> Bool
isLatin1 c = ord c < 256

isAsciiUpper :: Char -> Bool
isAsciiUpper = FP.isUpper

isAsciiLower :: Char -> Bool
isAsciiLower = FP.isLower

toUpper :: Char -> Char
toUpper c =
  let n = ord c
  in if n >= 97 && n <= 122 then chr (n - 32)
     else if (n >= 0xE0 && n <= 0xF6) || (n >= 0xF8 && n <= 0xFE) then chr (n - 32)
     else if n >= 0x101 && n <= 0x17F && rem n 2 == 1 then chr (n - 1)
     else if (n >= 0x3B1 && n <= 0x3C1) || (n >= 0x3C3 && n <= 0x3CB) then chr (n - 32)
     else if n >= 0x430 && n <= 0x44F then chr (n - 32)
     else c

toLower :: Char -> Char
toLower c =
  let n = ord c
  in if n >= 65 && n <= 90 then chr (n + 32)
     else if (n >= 0xC0 && n <= 0xD6) || (n >= 0xD8 && n <= 0xDE) then chr (n + 32)
     else if n >= 0x100 && n <= 0x17E && rem n 2 == 0 then chr (n + 1)
     else if (n >= 0x391 && n <= 0x3A1) || (n >= 0x3A3 && n <= 0x3AB) then chr (n + 32)
     else if n >= 0x410 && n <= 0x42F then chr (n + 32)
     else c

toTitle :: Char -> Char
toTitle = toUpper

digitToInt :: Char -> Int
digitToInt c
  | c >= '0' && c <= '9' = ord c - ord '0'
  | c >= 'a' && c <= 'f' = ord c - ord 'a' + 10
  | c >= 'A' && c <= 'F' = ord c - ord 'A' + 10
  | otherwise            = error ("Data.Char.digitToInt: not a digit: " ++ show c)

intToDigit :: Int -> Char
intToDigit n
  | n >= 0 && n <= 9   = chr (ord '0' + n)
  | n >= 10 && n <= 15 = chr (ord 'a' + n - 10)
  | otherwise          = panic (strAppend "Data.Char.intToDigit: not a digit: " (showInt n))

showLitChar :: Char -> ShowS
showLitChar c rest
  | c > '\DEL' = showChar '\\' (showString (strToChars (showInt (ord c))) (protectEsc isDigit rest))
  | c == '\DEL' = showString "\\DEL" rest
  | c == '\\' = showString "\\\\" rest
  | c >= ' '  = showChar c rest
  | c == '\a' = showString "\\a" rest
  | c == '\b' = showString "\\b" rest
  | c == '\f' = showString "\\f" rest
  | c == '\n' = showString "\\n" rest
  | c == '\r' = showString "\\r" rest
  | c == '\t' = showString "\\t" rest
  | c == '\v' = showString "\\v" rest
  | otherwise = showChar '\\' (showString (strToChars (showInt (ord c))) (protectEsc isDigit rest))
  where
    protectEsc p s = case s of
      (x:_) | p x -> '\\' : '&' : s
      _           -> s

readLitChar :: ReadS Char
readLitChar [] = []
readLitChar ('\\':r) = readEsc r
readLitChar (c:r)    = [(c, r)]

readEsc :: ReadS Char
readEsc ('a':r)  = [('\a', r)]
readEsc ('b':r)  = [('\b', r)]
readEsc ('f':r)  = [('\f', r)]
readEsc ('n':r)  = [('\n', r)]
readEsc ('r':r)  = [('\r', r)]
readEsc ('t':r)  = [('\t', r)]
readEsc ('v':r)  = [('\v', r)]
readEsc ('\\':r) = [('\\', r)]
readEsc ('"':r)  = [('"', r)]
readEsc ('\'':r) = [('\'', r)]
readEsc ('^':c:r) | c >= '@' && c <= '_' = [(chr (ord c - ord '@'), r)]
readEsc ('o':r) =
  let (ds, rest) = span isOctDigit r
  in if null ds then [] else [(chr (foldl (\a d -> a * 8 + digitToInt d) 0 ds), rest)]
readEsc ('x':r) =
  let (ds, rest) = span isHexDigit r
  in if null ds then [] else [(chr (foldl (\a d -> a * 16 + digitToInt d) 0 ds), rest)]
readEsc r@(c:_) | isDigit c =
  let (ds, rest) = span isDigit r
  in [(chr (foldl (\a d -> a * 10 + digitToInt d) 0 ds), rest)]
readEsc ('N':'U':'L':r) = [(chr 0, r)]
readEsc ('D':'E':'L':r) = [(chr 127, r)]
readEsc _ = []

lexLitChar :: ReadS [Char]
lexLitChar [] = []
lexLitChar ('\\':c:r) = [(['\\', c], r)]
lexLitChar (c:r)      = [([c], r)]
