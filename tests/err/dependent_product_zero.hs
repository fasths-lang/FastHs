module Main where
import Data.Sized
bad :: (1 <= n) => Vec (m * n) Int -> Int
bad xs = first xs

main :: IO ()
main = return ()
