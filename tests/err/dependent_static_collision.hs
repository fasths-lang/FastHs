module Main where
data Fn = Term
type family Fn (n :: Nat) :: Nat where
  Fn k = k

main :: IO ()
main = return ()
