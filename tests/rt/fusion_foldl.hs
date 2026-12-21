module Main where

main :: IO ()
main = withRegion 4096 $ printInt
  (foldl (\a i -> if i == 1 then panic "consumer" else a + i) 0
          (map (\i -> if i == 2 then panic "producer" else i) [1..2]))
