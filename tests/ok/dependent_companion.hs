module Main where
newtype T (n :: Nat) = T Int

type family Fib (n :: Nat) :: Nat where
  Fib 0 = 0
  Fib 1 = 1
  Fib (k+2) = Fib (k+1) + Fib k

type family Mix (a :: Nat) (n :: Nat) (b :: Nat) :: Nat where
  Mix x 1 y = y
  Mix x (k+2) y = Mix x k y + Mix x (k+1) y
  Mix x 0 y = x

type family Cost (n :: Nat) (fee :: Nat) :: Nat where
  Cost 0 p = 2
  Cost 1 p = 3
  Cost 2 p = 5
  Cost (k+3) p = Cost k p + 2*Cost (k+1) p + Cost (k+2) p + p + k*k

symbolic :: T a -> T b -> T (Mix a 40 b) -> T (63245986*a + 102334155*b)
symbolic _ _ t = t
fib :: T (Fib 100) -> T 354224848179261915075
fib t = t
cost :: T (Cost 60 7) -> T 193898220829896009049
cost t = t

value :: T n -> Int
value (T x) = x
main :: IO ()
main = do
  printInt (value (fib (T 1)))
  printInt (value (cost (T 2)))
  printInt (value (symbolic (T 0 :: T 1) (T 0 :: T 2) (T 3)))
