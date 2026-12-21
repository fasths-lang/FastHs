module Main where
import Data.Sized
ask :: (0 < n) => Int -> Int
ask i = i
bad :: Int
bad = ask 1

main :: IO ()
main = return ()
