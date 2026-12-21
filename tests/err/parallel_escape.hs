module Main where
import Control.Concurrent

main :: IO ()
main = withRegion 65536 $ do
  let xs = [1..10]
  printInt (length (parGenerate 2 5 (\i -> primListSlice xs i 1)))
