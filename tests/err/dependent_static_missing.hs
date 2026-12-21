module Main where
type family Fn (n :: Nat) :: Nat where
  Fn 0 = 1

main :: IO ()
main = return ()
