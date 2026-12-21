module Main where
import Data.Sized
bad :: Vec n Int -> Vec (2*n) Int
bad x =
  let double i a = if i <= 0 then append a a else double (i-1) (append a a)
  in double 3 x

main :: IO ()
main = return ()
