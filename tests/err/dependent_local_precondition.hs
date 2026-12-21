module Main where
import Data.Sized
bad :: Vec 0 Int -> Int
bad v =
  let headOf :: (0 < n) => Vec n Int -> Int
      headOf xs = first xs
  in headOf v

main :: IO ()
main = return ()
