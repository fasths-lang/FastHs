module Main where
import Data.Sized
bad :: (some (a :: Size) | Vec a Int) -> (some (b :: Size) | Vec b Int) -> Int
bad (Pack n xs) (Pack m ys) =
  if eqSize n m then dot xs ys else dot ys xs

main :: IO ()
main = return ()
