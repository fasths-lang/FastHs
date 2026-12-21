module Main where
import Data.Array

main :: IO ()
main = withRegion 1048576 $ do
  let a = array (0, 512) [(1, 10)] :: Array Int Int
      b = a // [(512, 2)]
  printInt (accum (+) b [(511, 1)] ! 511)
