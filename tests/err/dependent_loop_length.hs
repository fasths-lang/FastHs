module Main where
import Data.Sized
bad :: Vec 3 Int -> Vec 2 Int -> Int
bad x y = ifoldl (\a j v -> a + v + index y j) 0 x

main :: IO ()
main = return ()
