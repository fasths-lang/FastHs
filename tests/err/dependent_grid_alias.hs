module Main where
newtype T (n :: Nat) = T Int
-- x^3 and 3*x^2-2*x coincide at 0,1,2 only.
type family Cubic (x :: Nat) (n :: Nat) :: Nat where
  Cubic a 0 = a*a*a+2*a
  Cubic a (k+1) = (Cubic a k * (k+2))/(k+1)
bad :: T (Cubic a n) -> T (3*a*a*(n+1))
bad t = t
main :: IO ()
main = return ()
