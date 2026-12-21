module Main where
import Control.Concurrent

main :: IO ()
main = withRegion 65536 $ do
  let nested i = sum (parGenerate 2 10 (\k -> i + k))
  printInt (sum (parGenerate 2 8 nested))
