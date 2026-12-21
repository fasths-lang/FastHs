module Main where
type family Bad (n :: Nat) (d :: Nat) :: Nat where
  Bad n d = n/(d*d)

main :: IO ()
main = return ()
