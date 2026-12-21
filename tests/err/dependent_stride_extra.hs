module Main where
newtype T (n :: Nat) = T Int
type family Step (n :: Nat) :: Nat where
  Step 0 = 0
  Step 1 = 0
  Step (k+2) = Step (k+1) + 1
bad :: T (Step n) -> T (n/2)
bad x = x

main :: IO ()
main = return ()
