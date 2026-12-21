module Main where
newtype T (n :: Nat) = T Int
type family F (n :: Nat) :: Nat where
  F 0 = 0
  F (k+1) = F k + (k+1)*(k+1)*(k+1)
bad :: T (F n) -> T ((n*(n+1)/2)*(n*(n+1)/2)+1)
bad x = x

main :: IO ()
main = return ()
