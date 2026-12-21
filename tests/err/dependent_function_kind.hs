module Main where
type family Apply (f :: Nat -> Nat) (n :: Nat) :: Nat where
  Apply f n = f n
type family Flip (n :: Bool) :: Bool where
  Flip True = False
  Flip False = True
newtype T (n :: Nat) = T Int
bad :: T (Apply Flip 3)
bad = T 1
main :: IO ()
main = return ()
