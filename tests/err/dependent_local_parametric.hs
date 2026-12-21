module Main where
import Data.Sized
bad :: Vec 2 Int -> Vec 3 Int
bad v = let ident x = x in ident v

main :: IO ()
main = return ()
