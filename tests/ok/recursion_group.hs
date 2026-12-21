module Main where

first :: Int -> Int -> Int -> Int
first n a b = if n == 0 then a+b else second (n-1) b (a+1)

second :: Int -> Int -> Int -> Int
second n a b = if n == 0 then a+b else third (n-1) b (a+3)

third :: Int -> Int -> Int -> Int
third n a b = if n == 0 then a+b else first (n-1) b (a+7)

one :: Int -> Int
one n = n*n + xorI n 19

two :: Int -> Int
two x = x*x + xorI x 19

other :: Int -> Int
other x = x*x + xorI x 21

project :: a -> Int -> Int
project _ v = v*v + 7

main :: IO ()
main = do
  n <- readInt
  printInt (first n 1 2)
  printInt (second n 2 5)
  printInt (one n + two (n+1) + other n)
  printInt (project 'A' n - project (13 :: Int) (n+1))
