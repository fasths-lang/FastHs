module Main where
import Data.Sized
bad :: Vec n Int -> Vec (n+2) Int
bad xs = tabulate (sizeOf xs * 2) finInt

main :: IO ()
main = return ()
