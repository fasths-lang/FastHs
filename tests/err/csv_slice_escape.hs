module Main where

import Data.CSV

main :: IO ()
main = do
  result <- withRegion 65536 (return (parseCSVStr "a,b"))
  case result of
    Right (row:_) -> printInt (length row)
    _ -> printInt 0
