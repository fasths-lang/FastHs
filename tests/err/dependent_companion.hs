module Main where
newtype T (n :: Nat) = T Int
type family Mix (a :: Nat) (n :: Nat) (b :: Nat) :: Nat where
  Mix x 0 y = x
  Mix x 1 y = y
  Mix x (k+2) y = Mix x k y + Mix x (k+1) y
bad :: T a -> T b -> T (Mix a 40 b) -> T (63245986*a + 102334156*b)
bad _ _ t = t
main :: IO ()
main = return ()
