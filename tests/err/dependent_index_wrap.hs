module Main where
import Data.Sized
bad :: Vec (9223372036854775807 + 1) Int -> Vec 0 Int
bad v = v

main :: IO ()
main = return ()
