module Main where

import Data.ByteScan

main :: IO ()
main = printInt (mask32 "012345678901234567890123456789a" 0 0 255)
