module Main where
type family F (n :: Nat) :: Nat -> Nat where
  F n = (\x -> F x n)
main :: IO ()
main = return ()
