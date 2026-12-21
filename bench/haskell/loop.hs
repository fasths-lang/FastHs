module Main where

go :: Int -> Int -> Int
go 0 acc = acc
go i acc =
  let acc' = acc + (i `rem` 7) * i
  in acc' `seq` go (i - 1) acc'

main :: IO ()
main = do
  s <- getLine
  let n = read s :: Int
  print (go n 0)
