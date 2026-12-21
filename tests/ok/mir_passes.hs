module MirPasses where

data Choice = A Int Int | B Int

choose :: Int -> Choice -> Int
choose mode x =
  if mode == 2 then case x of
    A a b -> a * b
    B b -> b + 100000
  else 55555

pair :: Int -> Int
pair x =
  let p = A x 7
  in case p of
       A a b -> a + b
       B b -> b

tuple :: Int -> Int
tuple x =
  let p = (x, 13)
  in case p of
       (a, b) -> a - b

combine :: Int -> Int -> Int
combine x y =
  let a = x * y
      b = x * y
  in a + b + x

dead :: Int -> Int
dead n = let unused = n * 777 in n + 1

leaf :: Int -> Int
leaf n = n * 353

branch :: Int -> Int -> Int
branch x y =
  let a = x * y
  in if x < y then a + x * y else a - x * y

diamond :: Int -> Int
diamond n =
  let z = if n < 0 then n + 1 else n - 1
  in z * n

joinValue :: Int -> Int
joinValue n =
  let k = if n < 0 then 3 else 3
  in if k == 3 then n else 49153

mixed :: Int -> Choice -> Int
mixed n ch = case ch of
  A a b -> n + a - b
  B b -> n - b

mayLoop :: Int -> Int
mayLoop 0 = 0
mayLoop n = mayLoop (n - 1)

main :: IO ()
main = do
  n <- readInt
  let ignored = mayLoop n
  printInt (choose 2 (A n 3) + combine n (n + 1) + pair n + dead n)
  printInt (branch n 9 + branch n 4 + leaf n + tuple n)
  printInt (diamond n + diamond (0 - n) + joinValue n)
  printInt (mixed 4 (A n 1) + mixed 9 (B n))
