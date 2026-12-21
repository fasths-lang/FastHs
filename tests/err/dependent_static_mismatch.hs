module Main where
type family Fn (n :: Nat) :: Nat where
  Fn 0 = 1
  Fn (k + 1) = 2 * Fn k
newtype Mark (n :: Nat) = Mark Int
bad :: Mark (Fn 4) -> Mark 15
bad x = x

main :: IO ()
main = return ()
