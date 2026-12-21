module Main where
import Data.Sized
apply :: (forall (n :: Nat). Vec n Int -> Vec n Int) -> Vec 3 Int -> Vec 3 Int
apply f xs = f xs
constant :: Vec 2 Int -> Vec 2 Int
constant xs = xs
bad :: Vec 3 Int -> Vec 3 Int
bad xs = apply constant xs

main :: IO ()
main = return ()
