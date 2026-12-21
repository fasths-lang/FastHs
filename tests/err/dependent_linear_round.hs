module Main where
import Data.Sized
bad :: (2 * n >= 0) => Vec n a -> a
bad xs = first xs

main :: IO ()
main = return ()
