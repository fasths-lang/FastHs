module Main where
import Data.Sized
bad :: (n*m == n*k) => Vec m Int -> Vec k Int
bad v = v

main :: IO ()
main = return ()
