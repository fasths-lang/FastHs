module Main where

import Control.Concurrent
import System.FileView

main :: IO ()
main = withRegion 65536 $ do
  let f i = i + maybe 0 strLen (unIO (readFileView "file") World)
  printInt (sum (parGenerate 2 8 f))
