module Main where

import Control.Concurrent

-- Force materialization even when sum fusion is enabled.
main :: IO ()
main = withRegion 64 (printInt (last (parGenerate 4 100 (\i -> i))))
