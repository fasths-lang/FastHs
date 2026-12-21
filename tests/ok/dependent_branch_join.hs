module Main where
import Data.Sized
data Side = L | R
hold :: Vec n Int -> Vec n Int
hold v = v

pick :: (0<n,0<m) => Side -> Vec n Int -> Vec m Int -> Int
pick side xs ys =
  let loop i a b = if i > 0 then loop (i-1) b a else case side of
                     L -> first a
                     R -> first b
  in loop 2 xs ys

join :: (n==m) => Bool -> Vec n Int -> Vec m Int -> Vec n Int
join flag xs ys =
  let loop i a b = if i > 0 then loop (i-1) b a else if flag then hold a else hold b
  in loop 3 xs ys

rotate :: (0<n,0<m,0<k) => Vec n Int -> Vec m Int -> Vec k Int -> Int
rotate xs ys zs =
  let loop i a b c = if i>0 then loop (i-1) b c a else first c
  in loop 2 xs ys zs

main :: IO ()
main = withRegion 65536 $ do
  let x = tabulate 2 (\i -> finInt i + 7)
      y = tabulate 2 (\i -> finInt i + 9)
  printInt (pick L x y + pick R x y)
  printInt (first (join True x y))
  printInt (rotate x y x)
