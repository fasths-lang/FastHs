module Main where
import Data.Sized
raw :: [a] -> a -> [a]
raw xs a = primListPoke xs 0 a

main :: IO ()
main = return ()
