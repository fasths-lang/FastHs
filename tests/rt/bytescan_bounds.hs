module Main where

import Data.ByteScan

main :: IO ()
main = printInt (mask32 "A012345678901234567890123456789a" (-1) 0 255)
