module Main where

import Control.Concurrent

main :: IO ()
main = withRegion 65536 $ do
  _ <- putStr "buffered"
  printInt (sum (parGenerate 4 100 (\i -> if i >= 0 then panic "worker failed" else i)))
