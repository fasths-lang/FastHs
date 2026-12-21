module Main where
import Data.Sized
wrong :: foreach (n :: Size) -> Vec n Int
wrong n = tabulate 3 finInt

main :: IO ()
main = return ()
