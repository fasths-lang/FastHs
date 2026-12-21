module Main where

data Choice = Add Int Int | Other Int

select :: Int -> Choice -> Int
select mode c =
  if mode == 2 then case c of
    Add x y -> x + y
    Other n -> n * 9
  else 1123

fields :: Int -> Int
fields x =
  let p = (x, 5)
  in case p of
    (n, k) -> n * k

leaf :: Int -> Int
leaf x = xorI x 17

step :: Int -> Int -> Int
step x y =
  let discard = x * 777
      a = x * y
      b = x * y
      z = if x < y then a + (x * y) else a - (x * y)
      k = if y > 0 then 3 else 3
  in if k == 3 then b + z + leaf x else 999

go :: Int -> Int -> Int
go 0 acc = acc
go i acc =
  let x = select 2 (Add i 3)
      y = fields (andI acc 255)
  in go (i - 1) (acc + step x y)

main :: IO ()
main = do
  n <- readInt
  printInt (go n 0)
