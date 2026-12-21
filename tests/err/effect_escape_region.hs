module Main where
import Control.Concurrent

main :: IO ()
main = withRegion 65536 $ do
  let f i = unIO (withRegion 64 (return i)) World
  printInt (sum (parGenerate 2 8 f))
