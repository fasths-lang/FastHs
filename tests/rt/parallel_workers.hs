module Main where

import Control.Concurrent

main :: IO ()
main = withRegion 128 (printInt (sum (parGenerate 65 4 (\i -> i))))
