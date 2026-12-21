module Main where
type family Fn (n :: Nat) :: Nat where
  Fn 0 = 1
  Fn (k + 1) = Fn k
newtype Mark (n :: Nat) = Mark Int
bad :: Mark (Fn 9999999999999999999999999)
bad = Mark 1

main :: IO ()
main = return ()
