module Fib where

fib :: Int -> Int
fib 0 = 0
fib 1 = 1
fib n = fib (n - 1) + fib (n - 2)

main :: Effect [Console] ()
main = do
  n <- readInt
  printInt (fib n)
