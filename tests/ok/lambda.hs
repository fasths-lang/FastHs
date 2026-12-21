module LambdaTest where

data Opt a = None | Some a

apply :: (a -> b) -> a -> b
apply f x = f x

applyTwice :: (a -> a) -> a -> a
applyTwice f x = f (f x)

addN :: Int -> Int -> Int
addN n x = applyTwice (\y -> y + n) x

sumStep :: Int -> Int -> Int
sumStep n k =
  let go 0 acc = acc
      go i acc = go (i - 1) (acc + n)
  in go k 0

mapOpt :: (a -> b) -> Opt a -> Opt b
mapOpt _ None     = None
mapOpt f (Some v) = Some (f v)

fromOpt :: Int -> Opt Int -> Int
fromOpt d None     = d
fromOpt _ (Some v) = v

inc :: Int -> Int
inc x = x + 1

dec :: Int -> Int
dec x = x - 1

mkAdder :: Int -> Int -> Int
mkAdder n = \x -> x + n

main :: IO ()
main = do
  n <- readInt
  printInt (addN n 10)
  printInt (sumStep n 4)
  printInt (fromOpt 0 (mapOpt (\v -> v * n) (Some 3)))
  printInt (fromOpt (-1) (mapOpt (\v -> v * n) None))
  printInt (apply (if n > 0 then inc else dec) 3)
  printInt (apply (if n < 0 then inc else dec) 3)
  let adder = mkAdder n
  printInt (adder 100)
