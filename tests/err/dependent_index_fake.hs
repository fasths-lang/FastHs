module Main where
import Data.Sized hiding (eqSize)
eqSize :: Size -> Size -> Bool
eqSize _ _ = True
bad :: (some (a :: Size) | Vec a Int) -> (some (b :: Size) | Vec b Int) -> Int
bad (Pack n xs) (Pack m ys) =
  if eqSize n m then dot xs ys else 0

main :: IO ()
main = return ()
