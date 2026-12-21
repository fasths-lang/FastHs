module Main where

import qualified Data.CSV as CSV
import qualified Data.Aeson as J
#ifndef LEGACY
import Data.ByteScan (validUTF8, population)
import Data.JSON.Scan
#endif

jsonLength :: Either String J.Value -> Int
jsonLength (Right (J.Array xs)) =
  let size (J.String s) = length s
      size _ = 0
  in sum (map size xs)
jsonLength _ = -1

scalar :: Str -> Int -> Bool -> Bool -> Int -> Int
scalar s i q e total =
  if i == strLen s then total
  else let c = strAt s i
           punct = c == '{' || c == '}' || c == '[' || c == ']' || c == ':' || c == ','
           next = if not q && punct then total + 1 else total
       in if e then scalar s (i + 1) q False next
          else if c == '"' then scalar s (i + 1) (not q) False next
          else scalar s (i + 1) q (q && c == '\\') next

#ifndef LEGACY
batch :: Str -> Int -> ScanState -> Int -> Int
batch s i state total =
  if i >= strLen s then total
  else let (m, next) = structuralMask s i state
       in batch s (i + 32) next (total + population m)
#endif

consume :: Str -> Str -> Int
consume mode s =
  if strEq mode "csv" then
    case CSV.parseCSV (strToChars s) of
      Right rows -> sum (map (\r -> sum (map length r)) rows)
      Left _ -> -1
  else if strEq mode "json" then jsonLength (J.decodeValue (strToChars s))
  else if strEq mode "scan" then scalar s 0 False False 0
#ifndef LEGACY
  else if strEq mode "csv-str" then
    case CSV.parseCSVStr s of
      Right rows -> sum (map (\r -> sum (map strLen r)) rows)
      Left _ -> -1
  else if strEq mode "json-str" then jsonLength (J.decodeValueStr s)
  else if strEq mode "scan-mask" then batch s 0 initialState 0
  else if strEq mode "valid" then if validUTF8 s then strLen s else -1
#endif
  else length (strToChars s)

run :: Str -> Str -> Int -> Int -> IO Int
run _ _ 0 acc = return acc
run mode s k acc = do
  n <- withRegion (192 * 1024 * 1024) (return (consume mode s))
  run mode s (k-1) (acc+n)

main :: IO ()
main = withRegion (256 * 1024 * 1024) $ do
  args <- getArgs
  case args of
    [mode, path] -> do
      s <- readFile path
      k <- readInt
      n <- run mode s k 0
      printInt n
    _ -> exitWith 2
