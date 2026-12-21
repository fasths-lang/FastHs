module Main where
type family Fn (n :: Nat) :: Nat where
  Fn 0 = Fn 0
  Fn (k + 1) = k

main :: IO ()
main = return ()
