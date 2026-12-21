module Main where
import Data.Sized
bad :: Vec 2 Int -> Vec 3 Int -> Vec 3 Int
bad captured v =
  let f i xs = if i <= 0 then xs else g (i-1) (Data.Sized.map (+1) xs)
      g i xs = if i <= 0 then captured else f (i-1) xs
  in f 2 v

main :: IO ()
main = return ()
