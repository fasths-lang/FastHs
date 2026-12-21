module Main where
import Data.Sized
bad :: (n <= 3) => Vec (n*n*n + 2*n) Int -> Vec (3*n*n) Int
bad v = v

main :: IO ()
main = return ()
