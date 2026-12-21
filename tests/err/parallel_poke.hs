module Main where
import Control.Concurrent

mutate :: [Int] -> Int -> Int
mutate xs i = primPackedAt (primListPoke xs 0 i) 0

main :: IO ()
main = withRegion 65536 $ do
  let shared = [1..10]
  printInt (sum (parGenerate 4 10 (mutate shared)))
