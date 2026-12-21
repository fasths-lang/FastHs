module Main where
newtype T (n :: Nat) = T Int

type family Exp (a :: Nat) (n :: Nat) :: Nat where
  Exp a 0 = 1
  Exp a (k+1) = a * Exp a k
product :: T (Exp a (n+m)) -> T (Exp a n * Exp a m)
product x = x
type family Tower (a :: Nat) (n :: Nat) :: Nat where
  Tower a 0 = a
  Tower a (k+1) = Tower a k * Tower a k
doubling :: T (Tower a n) -> T (Exp a (Exp 2 n))
doubling x = x
type family Wheel (n :: Nat) :: Nat where
  Wheel 0 = 0
  Wheel (k+1) = (Wheel k * Wheel k + 1)%13
period :: T (Wheel (n+4)) -> T (Wheel n)
period x = x
huge :: T (Wheel 100000000000000000000000003) -> T 5
huge t = t
value :: T n -> Int
value (T v) = v
main :: IO ()
main = printInt (value (huge (T 7)))
