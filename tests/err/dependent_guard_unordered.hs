module Main where
import Data.Sized
bad :: Vec n Int -> Vec m Int -> Int
bad xs ys = if eqSize (sizeOf xs) (sizeOf ys) then 0 else first xs

main :: IO ()
main = return ()
