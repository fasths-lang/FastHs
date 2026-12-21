module Main where
import Data.Sized
bad :: Vec e Int -> Effect e Int
bad _ = return 0
main :: IO ()
main = return ()
