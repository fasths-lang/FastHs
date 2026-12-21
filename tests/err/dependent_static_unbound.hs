module Main where
type family Fn (n :: Nat) :: Nat where
  Fn x = n

main :: IO ()
main = return ()
