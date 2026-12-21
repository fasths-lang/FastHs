module Main where
newtype T (n :: Nat) = T Int

type family Scaled (x :: Nat) (y :: Nat) (n :: Nat) :: Nat where
  Scaled a b 0 = a*a+3*a*b+b+1
  Scaled a b (k+1) = (Scaled a b k * (k+2)*(k+2))/((k+1)*(k+1))
square :: T (Scaled a b n) -> T ((a*a+3*a*b+b+1)*(n+1)*(n+1))
square t = t
type family Curve (x :: Nat) (n :: Nat) :: Nat where
  Curve a 0 = a
  Curve a 1 = 2*a
  Curve a (k+2) = (Curve a k + Curve a (k+1) + a*(6*k+7))/2
curve :: T (Curve x n) -> T (x*(n*n+1))
curve t = t
value :: T n -> Int
value (T v) = v
main :: IO ()
main = printInt (value (square (T 5))+value (curve (T 7)))
