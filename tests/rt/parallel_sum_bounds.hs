module Main where
import Control.Concurrent
main :: IO ()
main = withRegion 8192 $ do
  let xs = [1..3]
  printInt (sum (parMap 3 (\i -> primPackedAt xs i) [0..3]))
