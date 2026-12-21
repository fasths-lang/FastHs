module TailRec where

sumTo :: Int -> Int -> Int
sumTo 0 acc = acc
sumTo n acc = sumTo (n - 1) (acc + n)

main :: IO ()
main = printInt (sumTo 10000000 0)
