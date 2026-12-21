module Main where
import Data.Sized
bad :: Vec 1 Int -> Vec 2 Int
bad xs = slice 9223372036854775807 2 xs

main :: IO ()
main = return ()
