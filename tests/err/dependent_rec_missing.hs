module Main where
import Data.Sized
bad :: Vec 2 Int -> Vec 3 Int -> Vec 3 Int
bad x y =
  let loop i xs ys = if i == 0 then xs else loop (i-1) (Data.Sized.map (+1) xs) (Data.Sized.map (+1) ys)
  in loop 2 x y

main :: IO ()
main = return ()
