module Main where
import Control.Concurrent

main :: IO ()
main = withRegion 8192 $ do
  putStr "a, \"x\"\\\n"
  let xs = parGenerate 3 6 (\i -> i * 2)
  printInt (primPackedAt xs 4)
  let ys = parMap 2 (\i -> i * 2 + 1) xs
  printInt (primPackedAt ys 5)
