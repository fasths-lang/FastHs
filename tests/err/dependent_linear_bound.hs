module Main where
import Data.Sized
bad :: Vec 2 Int -> Vec 2 Int
bad v = slice 1 2 v

main :: IO ()
main = return ()
