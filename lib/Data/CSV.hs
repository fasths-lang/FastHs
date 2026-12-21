module Data.CSV
  ( Record
  , CSV
  , parseCSV
  , parseCSVWith
  , parseCSVStr
  , parseCSVStrWith
  , parseCSVRecords
  , encodeCSV
  , encodeCSVWith
  ) where

import FastPrelude
import Data.ByteScan (mask32, trailingZeros)
import qualified Data.List as L
import qualified Data.Map as M

type Record = [String]
type CSV    = [Record]

-- One forward cursor. Plain fields and quoted fields without doubled
-- quotes borrow the input region. Only unescaping needs a new byte string.
parseFields :: (Str -> a) -> Char -> Str -> Either String [[a]]
parseFields convert delim bs =
  let n = strLen bs
      ascii = ord delim < 128
      sep = if ascii then "" else strFromChars [delim]
      width = if ascii then 1 else strLen sep
      atSep i = if ascii then strAt bs i == delim
                else n - i >= width && strEq (strSlice bs i width) sep
      quoteEnd i =
        if i >= n then n
        else if n - i >= 32 then
          let hits = mask32 bs i 34 255
          in if hits == 0 then quoteEnd (i + 32) else i + trailingZeros hits
        else if strAt bs i == '"' then i else quoteEnd (i + 1)
      quoted start chunks =
        let i = quoteEnd start
        in if i >= n then Left "unterminated quoted field in CSV"
           else if i + 1 < n && strAt bs (i + 1) == '"' then
             quoted (i + 2) (strSlice bs start (i - start + 1) : chunks)
           else
             let tail = strSlice bs start (i - start)
                 field = if null chunks then tail else strConcat (reverse (tail : chunks))
             in Right (field, i + 1)
      plainEnd i =
        if i >= n then n
        else if ascii && n - i >= 32 then
          let hits = orI (mask32 bs i (ord delim) 255)
                         (orI (mask32 bs i 10 255) (mask32 bs i 13 255))
          in if hits == 0 then plainEnd (i + 32) else i + trailingZeros hits
        else if atSep i || strAt bs i == '\n' || strAt bs i == '\r' then i
        else plainEnd (i + 1)
      field i =
        if i < n && strAt bs i == '"' then quoted (i + 1) []
        else let j = plainEnd i in Right (strSlice bs i (j - i), j)
      row i fields = do
        (value, j) <- field i
        let acc = convert value : fields
        if j >= n then Right (reverse acc, j)
        else if atSep j then row (j + width) acc
        else case strAt bs j of
               '\r' -> Right (reverse acc, if j + 1 < n && strAt bs (j + 1) == '\n' then j + 2 else j + 1)
               '\n' -> Right (reverse acc, j + 1)
               c -> Left ("unexpected character after quoted field: " ++ [c])
      rows i acc =
        if i >= n then Right (reverse acc)
        else do
          (r, j) <- row i []
          rows j (r : acc)
  in rows 0 []

parseCSVStrWith :: Char -> Str -> Either String [[Str]]
parseCSVStrWith = parseFields id

parseCSVStr :: Str -> Either String [[Str]]
parseCSVStr = parseCSVStrWith ','

parseCSVWith :: Char -> String -> Either String CSV
parseCSVWith delim input = parseFields strToChars delim (strFromChars input)

parseCSV :: String -> Either String CSV
parseCSV = parseCSVWith ','

-- Parse CSV with header row into a list of column-name -> value Maps.
parseCSVRecords :: String -> Either String [M.Map String String]
parseCSVRecords input = do
  rows <- parseCSV input
  case rows of
    [] -> Right []
    (hdr : body) -> Right (map (\r -> M.fromList (zip hdr r)) body)

escapeField :: Char -> String -> String
escapeField delim s =
  let needsQuote = any (\c -> c == delim || c == '"' || c == '\n' || c == '\r') s
      dblQuotes [] = []
      dblQuotes ('"' : cs) = '"' : '"' : dblQuotes cs
      dblQuotes (c : cs)   = c : dblQuotes cs
  in if needsQuote then '"' : dblQuotes s ++ "\"" else s

encodeCSVWith :: Char -> CSV -> String
encodeCSVWith delim rows =
  let encRow r = L.intercalate [delim] (map (escapeField delim) r)
  in L.intercalate "\n" (map encRow rows)

encodeCSV :: CSV -> String
encodeCSV = encodeCSVWith ','
