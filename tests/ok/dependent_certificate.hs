module Main where
newtype T (n :: Nat) = T Int

type family Square (n :: Nat) :: Nat where
  Square 0 = 0
  Square 1 = 1
  Square (k+2) = (Square k + Square (k+1) + 6*k + 7)/2
square :: T (Square n) -> T (n*n)
square t = t

type family Grow (n :: Nat) :: Nat where
  Grow 0 = 1
  Grow (k+1) = (Grow k * Grow k + Grow k)/(k+1)
grow :: T (Grow n) -> T (n+1)
grow t = t

type family Triangle (n :: Nat) :: Nat where
  Triangle 0 = 0
  Triangle 1 = 1
  Triangle (k+2) = (Triangle k + Triangle (k+1) + 3*k + 5)/2
tri :: T (Triangle n) -> T ((n*n+n)/2)
tri t = t

type family Power (x :: Nat) (n :: Nat) :: Nat where
  Power x 0 = x
  Power x (k+1) = (Power x k * (k+2)*(k+2)*(k+2))/((k+1)*(k+1)*(k+1))
cube :: T (Power 3 n) -> T (3*(n+1)*(n+1)*(n+1))
cube t = t

type family Chaos (n :: Nat) :: Nat where
  Chaos 0 = 2
  Chaos (k+1) = (Chaos k * Chaos k + k) % 101
chaos :: T (Chaos (n+1)) -> T ((Chaos n * Chaos n+n)%101)
chaos t = t

value :: T n -> Int
value (T i) = i
main :: IO ()
main = printInt (value (square (T 1)) + value (tri (T 2)) + value (grow (T 4)) + value (cube (T 8)))
