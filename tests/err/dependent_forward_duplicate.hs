module Main where
import Data.Sized
bad :: Vec n Int -> Vec m Int -> Vec (n+m) Int
bad u v =
  let f i x y = g i y x
      g i a b = if i == 0 then append b a else f (i-1) b b
  in f 2 u v

main :: IO ()
main = return ()
