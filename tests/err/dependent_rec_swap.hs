module Main where
import Data.Sized
bad :: Vec n Int -> Vec m Int -> Vec (n+m) Int
bad x y =
  let join i a b = if i == 0 then append a b else join (i-1) b b
  in join 2 x y

main :: IO ()
main = return ()
