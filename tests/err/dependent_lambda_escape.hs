module Main where
newtype T (n :: Nat) = T Int
type family Capture (n :: Nat) :: Nat -> Nat where
  Capture n = (\x -> n+x)
bad :: T (Capture x 3) -> T 6
bad t = t
main :: IO ()
main = return ()
