module Main where
import Data.Sized
bad :: foreach (n :: Size) -> Effect [] (Vec n Int)
bad n = do
  printInt 1
  return (tabulate n finInt)

main :: IO ()
main = return ()
