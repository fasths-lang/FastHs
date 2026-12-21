module Main where

import Delivery
import Render

main :: IO ()
main = do
  a <- readInt
  b <- readInt
  c <- readInt
  printInt (frameValue (final (scene a b c) (camera 1)))
