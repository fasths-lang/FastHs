module Batch where

term :: Int -> Int
term 0 = 0
term 1 = 1
term n = term (n-1) + term (n-2)

weighted :: Int -> Int -> Int
weighted 0 acc = acc
weighted n acc = weighted (n-1) (acc + rem n 7 * n)

filtered :: Int -> Int
filtered n = sum (filter (\x -> rem x 8 == 0) (map (\i -> 6*i+2) [1..n]))

batch :: Int -> Int -> Int
batch 0 state = state
batch count state =
  let n = andI state 1048575
      next = 33*state + term n + weighted n 0 + filtered n
  in batch (count-1) next

main :: IO ()
main = withRegion 1048576 $ do
  count <- readInt
  seed <- readInt
  printInt (batch count seed)
