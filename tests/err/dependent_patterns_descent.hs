module Main where
type family Bad (m :: Nat) (n :: Nat) :: Nat where
  Bad 0 0 = 0
  Bad (k + 1) n = Bad k (n + 1)
  Bad 0 (k + 1) = Bad 1 k

main :: IO ()
main = return ()
