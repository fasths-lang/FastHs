module Main where

import System.FileView

main :: IO ()
main = do
  view <- withRegion 4096 (readFileView "file")
  printInt (maybe 0 strLen view)
