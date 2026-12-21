module Main where
import Data.Sized
bad :: Vec 1 Int -> Int
bad x =
  let loop :: (0 < k) => Int -> Vec k Int -> Int
      loop i xs = if i == 0 then first xs else loop (i-1) (tabulate 0 finInt)
  in loop 2 x

main :: IO ()
main = return ()
