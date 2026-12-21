module Main where
import Data.Sized

mix :: Vec 9 Int -> Vec 9 Int -> Int
mix xs ys =
  let a = sumInt (slice 3 4 xs)
      b = sumInt (slice 2 5 ys)
      c = sumInt (slice 0 3 xs)
      d = sumInt (slice 7 2 ys)
  in (b+d)*2 + (a+c)

shared :: Vec 9 Int -> Int
shared xs =
  let a = sumInt (slice 0 3 xs)
      b = sumInt (slice 3 6 xs)
  in (a+b)*a

different :: Vec 9 Int -> Vec 9 Int -> Int
different xs ys = sumInt (slice 0 3 xs) + sumInt (slice 3 6 ys)

choose :: Bool -> Vec 9 Int -> Int
choose flag xs =
  if flag then sumInt (slice 0 3 xs) + sumInt (slice 3 6 xs)
  else sumInt (slice 3 4 xs) + sumInt (slice 1 2 xs)

main :: IO ()
main = withRegion 65536 $ do
  let x = tabulate 9 finInt
      y = tabulate 9 (\i -> finInt i+10)
  printInt (mix x y)
  printInt (shared x)
  printInt (different x y)
  printInt (choose True x)
  printInt (choose False x)
