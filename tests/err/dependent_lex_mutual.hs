module Main where
type family A (m :: Nat) (n :: Nat) :: Nat where
  A 0 n = 0
  A (i + 1) n = B i (n + 1)
type family B (m :: Nat) (n :: Nat) :: Nat where
  B m 0 = 0
  B m (j + 1) = A (m + 1) j

main :: IO ()
main = return ()
