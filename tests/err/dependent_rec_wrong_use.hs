module Main where
import Data.Sized
bad :: Vec 2 Int -> Vec 5 Int
bad x =
  let twice i v = if i == 0 then append v v else twice (i-1) v
  in twice 2 x

main :: IO ()
main = return ()
