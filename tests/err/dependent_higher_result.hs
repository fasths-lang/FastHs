module Main where
import Data.Sized
bad :: (forall (n :: Nat). Vec n Int -> Vec n Int) -> Vec 3 Int -> Vec 2 Int
bad f v = f v

main :: IO ()
main = return ()
