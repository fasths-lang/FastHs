module Main where
import Data.Sized
bad :: Vec n Int -> Vec m Int -> Vec n Int
bad xs ys = Data.Sized.append xs ys

main :: IO ()
main = return ()
