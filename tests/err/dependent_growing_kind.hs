module Main where
data Rose a = Leaf a | Fork (Rose (Maybe a))
type family Loop (x :: Rose Nat) :: Nat where
  Loop (Leaf n) = n
  Loop (Fork child) = Loop child

main :: IO ()
main = return ()
