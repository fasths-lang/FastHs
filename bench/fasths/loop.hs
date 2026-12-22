module Loop where

go :: Int -> Int -> Int
go 0 acc = acc
go i acc = go (i - 1) (acc + (i `rem` 7) * i)

main :: Effect [Console] ()
main = do
  n <- readInt
  printInt (go n 0)
