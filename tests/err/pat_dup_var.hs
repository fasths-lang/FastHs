module PatDupVarErr where

f :: Int -> Int -> Int
f x x = x

main :: IO ()
main = printInt (f 1 2)
