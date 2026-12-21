module Main where
type family Fn (b :: Bool) :: Nat where
  Fn b = 42
newtype Mark (n :: Nat) = Mark Int
bad :: Mark (Fn 2)
bad = Mark 1

main :: IO ()
main = return ()
