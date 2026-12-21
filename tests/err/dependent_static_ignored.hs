module Main where
type family Fn (x :: Nat) :: Nat where
  Fn n = 4
newtype B (b :: Bool) = B Int
newtype N (n :: Nat) = N Int
bad :: B n -> N (Fn n)
bad b = N 1

main :: IO ()
main = return ()
