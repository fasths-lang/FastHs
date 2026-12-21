module Main where
type family F (n :: Nat) :: Nat where
  F 0 = 0
  F (k+1000000) = k

main :: IO ()
main = return ()
