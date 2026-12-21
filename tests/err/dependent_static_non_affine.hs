module Main where
type family Fn (n :: Nat) :: Nat where
  Fn x = x * x
newtype Mark (n :: Nat) = Mark Int
bad :: Mark (Fn m) -> Mark m
bad x = x

main :: IO ()
main = return ()
