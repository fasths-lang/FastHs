module Main where
import Data.Sized
bad :: Vec n Int -> Vec m Int -> Int
bad x y = if ltSize 0 (sizeOf x) || ltSize 0 (sizeOf y) then first x else 0
main :: IO ()
main = return ()
