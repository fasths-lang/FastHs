module Main where
import Data.Sized
rotate :: (0<n,0<k) => Vec n Int -> Vec m Int -> Vec k Int -> Int
rotate xs ys zs =
  let loop i a b c = if i>0 then loop (i-1) b c a else first c
  in loop 2 xs ys zs

main :: IO ()
main = return ()
