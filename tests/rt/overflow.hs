module Overflow where

main :: IO ()
main = do
  d <- readInt
  let minI = (-9223372036854775807) - 1
  printInt (minI `quot` d)
