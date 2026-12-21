module Main where
import Data.Sized

choose :: (0<n,n<=m) => Vec n Int -> Vec m Int -> Vec n Int
choose x _ = x
run :: (0<n,n<=m) => Vec n Int -> Vec m Int -> Int
run xs ys =
  let keep i a b = if i == 0 then choose a b else keep (i-1) a (tabulate 0 finInt)
      readOne i a = if i > 0 then readOne (i-1) (append a a) else first a
  in readOne 2 (keep 3 xs ys)


main :: IO ()
main = return ()
