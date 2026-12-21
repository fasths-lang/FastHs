module Main where
type family Fn (n :: Nat) (x :: Nat) (y :: Nat) :: Nat where
  Fn 0 a b = a
  Fn (k + 1) a b = Fn k b a + 1
newtype Mark (n :: Nat) = Mark Int
bad :: Mark n -> Mark (Fn n 1 3)
bad x = Mark 1

main :: IO ()
main = return ()
