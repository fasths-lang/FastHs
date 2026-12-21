module Main where
type family Fn (n :: Nat) :: Nat where
  Fn k = k
type family Fn (n :: Nat) :: Nat where
  Fn x = x + 1

main :: IO ()
main = return ()
