module Main where
type family F (n :: Nat) :: Nat where
  F 0 = 0
  F 1 = 1
  F (k+2) = F (k+2)

main :: IO ()
main = return ()
