module Main where
import Data.Sized
f :: (0 < n) => Vec n a -> Int
f xs = f (slice 0 0 xs)

main :: IO ()
main = return ()
