module Main where
newtype T (n :: Nat) = T Int
type family Keep (x :: a) :: a where
  Keep x = x
bad :: T (Keep True) -> T 0
bad x = x

main :: IO ()
main = return ()
