module Main where
type family Fn (n :: Nat) :: Nat where
  Fn n = Other n
type family Other (n :: Nat) :: Nat where
  Other x = Fn x

main :: IO ()
main = return ()
