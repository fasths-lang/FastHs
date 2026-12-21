module Main where
type family F (x :: Maybe Nat) :: Nat where
  F Nothing = 1
  F (Just n) = n
newtype Label (n :: Nat) = Mk Int
bad :: Label (F (Just True))
bad = Mk 3

main :: IO ()
main = return ()
