module Main where
import Data.Sized
bad :: Vec 2 Int -> Vec 3 Int -> Int
bad x y =
  let both h = index (h x) (fin 2 1) + index (h y) (fin 3 2)
  in both (\v -> x)

main :: IO ()
main = return ()
