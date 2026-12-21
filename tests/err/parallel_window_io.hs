module Main where

import System.FileView (parWindowSum)

main :: IO ()
main = withRegion 65536 $ do
  let task s i = unIO (printInt i >> return (strLen s)) World
  printInt (parWindowSum 2 task ["hi"])
