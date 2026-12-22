module Rows where

square :: Int -> Effect [] Int
square n = pure (n * n)

report :: Effect e Int
  -> Effect [Console, e] ()
report task = do
  result <- task
  printInt result

main :: Effect [Console] ()
main = do
  n <- readInt
  report (square n)
