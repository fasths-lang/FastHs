module Main where
import Data.Sized
bad :: Vec 2 Int -> Vec 3 Int
bad x = keep x
  where
    keep :: forall (n :: Nat) a. Vec n a -> Vec n a
    keep y = y

main :: IO ()
main = return ()
