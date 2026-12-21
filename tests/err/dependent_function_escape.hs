module Main where
type family Apply (f :: Nat -> Nat) (n :: Nat) :: Nat where
  Apply f n = f n
type family Loop (n :: Nat) :: Nat where
  Loop n = Apply Loop n
main :: IO ()
main = return ()
