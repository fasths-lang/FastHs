module Main where
type family F (n :: Nat) :: Nat where
  F 0 = 0
  F 2 = 2
  F (k+3) = F k

main :: IO ()
main = return ()
