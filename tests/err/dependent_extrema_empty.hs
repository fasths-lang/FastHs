module Main where
import Data.Sized
bad :: Vec 0 Int -> Int
bad xs = minimumInt xs

main :: IO ()
main = return ()
