module Main where
newtype T (n :: Nat) = T Int

type family Fib (n :: Nat) :: Nat where
  Fib 0 = 0
  Fib 1 = 1
  Fib (k+2) = Fib (k+1) + Fib k
next :: T (Fib (n+4)) -> T (3*Fib (n+1)+2*Fib n)
next t = t

type family State (a :: Nat) (n :: Nat) :: Nat where
  State a 0 = 2
  State a 1 = a
  State a (k+2) = ((k+1)*State a (k+1)+State a k*State a k+a)%1009
step :: T (State a (n+2)) -> T (((n+1)*State a (n+1)+State a n*State a n+a)%1009)
step t = t
known :: T (State 3 150) -> T 958
known t = t

type family Fac (n :: Nat) :: Nat where
  Fac 0 = 1
  Fac (k+1) = (k+1)*Fac k
factorial :: T (Fac 20) -> T 2432902008176640000
factorial t = t
type family Fn (n :: Nat) :: Nat where
  Fn 0 = 1
  Fn (k+1) = Fn k * Fn k
squared :: T (Fn 2000) -> T 1
squared t = t

value :: T n -> Int
value (T x) = x
main :: IO ()
main = printInt (value (known (T 1))+value (factorial (T 2))+value (squared (T 4)))
