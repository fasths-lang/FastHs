module Main where
newtype T (n :: Nat) = T Int
-- The second window differs. A single repeated value
-- cannot establish period one.
type family Next (n :: Nat) :: Nat where
  Next 0 = 0
  Next 1 = 0
  Next (k+2) = (Next k * Next k + 1)%5
bad :: T (Next (n+1)) -> T (Next n)
bad t = t
main :: IO ()
main = return ()
