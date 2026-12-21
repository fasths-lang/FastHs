module Main where
import Control.Concurrent

main :: IO ()
main = withRegion 128 $ do
  w <- readInt
  a <- readInt
  b <- readInt
  c <- readInt
  l <- readInt
  h <- readInt
  printInt (sum (parMap w (\x -> a*x*x + b*x + c) [l..h]))
