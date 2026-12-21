module Main where

reduce :: [Int] -> [Int] -> Int -> Int -> Int -> Int
reduce xs ys i n s =
  if i == n then s else reduce xs ys (i+1) n (s+(primPackedAt xs i+primPackedAt ys i))

main :: IO ()
main = withRegion 4096 $ printInt (reduce [0..17] [0..16] 0 18 0)
