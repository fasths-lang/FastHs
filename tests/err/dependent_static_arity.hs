module Main where
type family Fn (n :: Nat) :: Nat where
  Fn x = x
newtype Mark (n :: Nat) = Mark Int
bad :: Mark (Fn 2 3)
bad = Mark 1

main :: IO ()
main = return ()
