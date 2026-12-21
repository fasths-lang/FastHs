module Main where
import Data.Sized
bad :: Vec 2 Int -> Vec 3 Int -> Vec 3 Int
bad captured v =
  let go i xs = if i <= 0 then captured else go (i-1) (Data.Sized.map (+1) xs)
  in go 2 v

main :: IO ()
main = return ()
