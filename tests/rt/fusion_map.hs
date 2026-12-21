module Main where

g :: Int -> Int
g i = if i == 2 then panic "inner" else i

f :: Int -> Int
f i = if i == 1 then panic "outer" else i

main :: IO ()
main = withRegion 4096 $ printInt (sum (map f (map g [1..2])))
