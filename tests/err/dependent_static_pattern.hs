module Main where
type family Fn (n :: Nat) :: Nat where
  Fn (x + 2) = x

main :: IO ()
main = return ()
