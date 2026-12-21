module Main where
newtype T (n :: Nat) = T Int
type family Inner (n :: Nat) :: Nat where
  Inner 0 = 1
  Inner (k+1) = Inner k + (k+1)
type family Outer (n :: Nat) :: Nat where
  Outer 0 = 0
  Outer (k+1) = Outer k + Inner (k+1)
bad :: T (Outer n) -> T (n*(n+1)*(n+2)/6)
bad x = x

main :: IO ()
main = return ()
