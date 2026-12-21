module Main where
import Data.Sized

widen :: Int -> Size
widen n = fromInteger (fromInt n)

literal :: Int -> Int
literal x = x + sizeInt 9223372036854775807

main :: IO ()
main = withRegion 131072 $ do
  n <- readInt
  printInt (sizeInt (widen n))
  printInt (sizeInt (widen n - 1))
  printInt (sizeInt (widen 0))
  printInt (literal 0)
