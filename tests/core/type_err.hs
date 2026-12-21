module TypeErrTest where

bad :: Int -> Int
bad x = if x then 1 else 2

main :: IO ()
main = printInt (bad 0)
