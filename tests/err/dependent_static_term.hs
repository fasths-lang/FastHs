module Main where
type family Fn (n :: Nat) :: Nat where
  Fn x = printInt x

main :: IO ()
main = return ()
