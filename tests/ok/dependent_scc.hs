module Main where
import Data.Sized

rotate :: (0<n,0<m,0<k) => Vec n Int -> Vec m Int -> Vec k Int -> Int
rotate xs ys zs =
  let f i a b c = if i>0 then g (i-1) b c a else first c
      g i a b c = h i a b c
      h i a b c = if i>0 then f (i-1) a b c else first b
  in f 4 xs ys zs
main :: IO ()
main = withRegion 65536 $ do
  let a = tabulate 1 (\i -> 1)
      b = tabulate 2 (\i -> 2)
      c = tabulate 3 (\i -> 3)
  printInt (rotate a b c)
