module Main where

import Control.Concurrent (parGenerate)
import Data.Bits (popCount)
import Data.ByteScan

main :: IO ()
main = withRegion 65536 $ do
  let s = "_A012345678901234567890123456789a"
      folded = mask32 s 1 65 223
  printInt (mask32 s 1 65 255)
  printInt (mask32 s 1 97 255)
  printInt folded
  printInt (mask32 (strSlice s 1 32) 0 321 (-1))
  printInt (mask32 s 0 127 0)
  printInt (leadingZeros folded)
  printInt (trailingZeros (mask32 s 1 97 255))
  printInt (leadingZeros 0 + trailingZeros 0)
  printInt (popCount (-1 :: Int))
  printInt (sum (parGenerate 2 256 (\i -> population (mask32 s 1 i 255))))
