module Main where
import Data.Sized

generic :: Vec n Int -> Vec m Int -> Vec n Int
generic u v =
  let choose i x y = if i == 0 then x else choose (i-1) x y
  in choose 2 u v

project :: Vec n Int -> Vec m Int -> Vec n Int
project x y =
  let loop i xs ys = if i == 0 then xs else loop (i-1) (Data.Sized.map (+1) xs) (append ys ys)
  in loop 2 x y

pass :: Vec n Int -> Vec m Int -> Vec (n+m) Int
pass u v =
  let f i x y = g i y x
      g i a b = if i == 0 then append b a else f (i-1) b a
  in f 2 u v

repeatLeft :: Vec n Int -> Vec m Int -> Vec (2*n) Int
repeatLeft x y =
  let loop i a b =
        let two = append a a
        in if i <= 0 then two else loop (i-1) a (append b b)
  in loop 1 x y

main :: IO ()
main = withRegion 65536 $ do
  let x = tabulate 2 finInt
      y = tabulate 3 (\i -> 5 + finInt i)
  printInt (sumInt (generic x y))
  printInt (first (project x y))
  printInt (sumInt (pass x y))
  printInt (sumInt (repeatLeft x y))
  printInt (sumInt (tabulate 2 finInt :: Vec 2 Int))
