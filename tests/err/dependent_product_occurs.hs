module Main where
import Data.Sized
use :: Vec n Int -> Vec (n*n) Int -> Int
use _ _ = 0
bad :: Vec m Int -> Int
bad v = use v v

main :: IO ()
main = return ()
