module Main where
import Data.Sized
bad :: (some (n :: Size) | Vec n Int)
bad = Pack 4 (tabulate 3 finInt)

main :: IO ()
main = return ()
