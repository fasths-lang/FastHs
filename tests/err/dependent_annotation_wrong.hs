module Main where
import Data.Sized
bad :: Vec 2 Int -> Vec 2 Int
bad x = (x :: Vec 3 Int)

main :: IO ()
main = return ()
