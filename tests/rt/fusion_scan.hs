module Main where
main :: IO ()
main = withRegion 4096 $ printInt
  (foldl (\a i -> if a == 0 then panic "consumer" else a+i) 0
          (scanl (\a i -> if i == 2 then panic "producer" else a+i) 0 [1..2]))
