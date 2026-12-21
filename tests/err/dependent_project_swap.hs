module Main where
import Data.Sized
bad :: Vec n Int -> Vec m Int -> Vec n Int
bad u v =
  let takeLeft i x y = if i == 0 then x else takeLeft (i-1) y x
  in takeLeft 2 u v

main :: IO ()
main = return ()
