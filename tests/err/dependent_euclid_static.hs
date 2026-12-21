module Main where
type family Bad (x :: Nat) :: Nat where
  Bad x = x / 0

main :: IO ()
main = return ()
