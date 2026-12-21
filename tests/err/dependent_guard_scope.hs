module Main where
import Data.Sized
bad :: Vec n Int -> Int
bad xs = if eqSize (sizeOf xs) 0 then first xs else 0

main :: IO ()
main = return ()
