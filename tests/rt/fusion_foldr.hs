module Main where

f :: Int -> Int
f i = if i == 1 then panic "first" else panic "second"

main :: IO ()
main = withRegion 4096 $ printInt (foldr (+) 0 (map f [1..2]))
