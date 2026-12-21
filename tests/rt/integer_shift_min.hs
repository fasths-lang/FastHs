module Main where
import FastPrelude
import Data.Bits
main :: IO ()
main = withRegion 262144 (print (shiftR (1 :: Integer) minBound))
