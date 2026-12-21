module Main where

early :: Int -> Int
early x = if x == 2 then panic "producer first" else x

main :: IO ()
main = withRegion 8192 $ printInt
  (sum (map (\x -> if x == 1 then panic "post" else x)
    (filter (\x -> x > 0) (map early [1..2]))))
