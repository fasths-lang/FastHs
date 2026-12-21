module Main where

import Data.ByteScan (validUTF8)
import Data.JSON.Scan

marks :: Str -> Int -> ScanState -> IO ()
marks s i state =
  if i >= strLen s then return ()
  else do
    let (m, next) = structuralMask s i state
    printInt m
    marks s (i + 32) next

check :: Str -> Int -> IO ()
check bytes i =
  if i >= strLen bytes then return ()
  else do
    let n = ord (strAt bytes i)
        s = strSlice bytes (i + 1) n
    printInt (if validUTF8 s then 1 else 0)
    printInt (foldl (\h c -> h * 31 + ord c) 0 (strToChars s))
    marks s 0 initialState
    check bytes (i + 1 + n)

main :: IO ()
main = withRegion (256 * 1024 * 1024) $ do
  args <- getArgs
  case args of
    [file] -> do
      bytes <- readFile file
      check bytes 0
    _ -> exitWith 2
