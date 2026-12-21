module Main where
import Data.List (foldl')

main :: IO ()
main = do
  n <- readLn :: IO Int
  let run k = foldl' (+) 0 (filter even (map (*3) [n-k,n-k-1..1]))
  print (sum (map run [0..39]))
