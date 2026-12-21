module Main where
type family Loop (x :: Nat) :: Nat where
  Loop 0 = Loop 0
  Loop (i + 1) = Loop i

main :: IO ()
main = return ()
