module Main where
import Data.Sized

type family Fib (n :: Nat) :: Nat where
  Fib 0 = 0
  Fib 1 = 1
  Fib (k+2) = Fib (k+1) + Fib k

type family Tri (n :: Nat) :: Nat where
  Tri 0 = 0
  Tri (k+1) = Tri k + (k+1)

type family Energy (n :: Nat) :: Nat where
  Energy 0 = 0
  Energy (k+1) = Energy k + ((k+1)*(k+1))

type family Cost (x :: Nat) (n :: Nat) :: Nat where
  Cost a 0 = a
  Cost a (k+1) = (a*(k+1)+3) + Cost a k

newtype T (n :: Nat) = T Int
energy :: T (Energy n) -> T ((n*(n+1)*(2*n+1))/6)
energy v = v
cost :: T (Cost a n) -> T (a + a*(n*(n+1)/2) + 3*n)
cost v = v
check :: Vec (Fib 10) Int -> Vec (Tri 10) Int
check x = x

main :: IO ()
main = withRegion 65536 $ printInt (sizeInt (sizeOf (check (tabulate 55 finInt))))
