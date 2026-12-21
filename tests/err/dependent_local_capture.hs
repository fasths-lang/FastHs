module Main where
import Data.Sized
bad :: Vec k Int -> Vec 3 Int -> Vec 3 Int
bad old v =
  let keep :: forall (n :: Nat). Vec n Int -> Vec n Int
      keep x = old
  in keep v

main :: IO ()
main = return ()
