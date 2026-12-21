module Main where
import Data.Sized
data Side = L | R
hold :: Vec n Int -> Vec n Int
hold v = v

pick :: (0<n) => Side -> Vec n Int -> Vec m Int -> Int
pick side xs ys =
  let loop i a b = if i > 0 then loop (i-1) b a else case side of
                     L -> first a
                     R -> first b
  in loop 2 xs ys

join :: (n==m) => Bool -> Vec n Int -> Vec m Int -> Vec n Int
join flag xs ys =
  let loop i a b = if i > 0 then loop (i-1) b a else if flag then hold a else hold b
  in loop 3 xs ys


main :: IO ()
main = return ()
