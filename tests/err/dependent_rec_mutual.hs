module Main where
import Data.Sized
bad :: Vec 3 Int -> Vec 3 Int
bad x =
  let f :: Int -> Vec k Int -> Vec k Int
      f i xs = if i == 0 then xs else g (i-1) xs
      g :: Int -> Vec 2 Int -> Vec 2 Int
      g i xs = if i == 0 then xs else f (i-1) xs
  in f 2 x

main :: IO ()
main = return ()
