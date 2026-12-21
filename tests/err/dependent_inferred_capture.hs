module Main where
import Data.Sized
both :: (forall (n :: Nat). Vec n Int -> Vec n Int) -> Vec 3 Int -> Vec 3 Int
both f xs = f xs
bad :: Vec k Int -> Vec 3 Int -> Vec 3 Int
bad captured xs =
  let f vs = const captured (Data.Sized.map (+1) vs)
  in both f xs

main :: IO ()
main = return ()
