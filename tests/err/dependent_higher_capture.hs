module Main where
import Data.Sized
apply :: (forall (n :: Nat). Vec n Int -> Vec n Int) -> Vec 3 Int -> Vec 3 Int
apply f xs = f xs
bad :: Vec k Int -> Vec 3 Int -> Vec 3 Int
bad captured xs = apply (\x -> captured) xs

main :: IO ()
main = return ()
