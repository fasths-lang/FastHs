module Main where
import Data.Sized
bad :: (some (a :: Size) | Vec a Int) -> (some (b :: Size) | Vec b Int) -> Int
bad (Pack n xs) (Pack m ys)
  | eqSize n m = dot xs ys
  | otherwise = dot xs ys

main :: IO ()
main = return ()
