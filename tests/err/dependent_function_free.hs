module Main where
type family Ignore (f :: Nat -> Nat) :: Nat where
  Ignore f = 0
newtype T (n :: Nat) = T Int
bad :: T (Ignore unknown)
bad = T 1
main :: IO ()
main = return ()
