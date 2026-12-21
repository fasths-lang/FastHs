module Main where
import Data.Sized
bad :: Vec 2 Int -> Vec 3 Int -> Vec 3 Int
bad captured ys =
  let loop :: Int -> Vec k Int -> Vec k Int
      loop i xs = if i == 0 then captured else loop (i-1) xs
  in loop 2 ys

main :: IO ()
main = return ()
