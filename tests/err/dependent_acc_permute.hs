module Main where
newtype T (n :: Nat) = T Int
type family F (n :: Nat) (a :: Nat) (b :: Nat) :: Nat where
  F 0 a b = a
  F (k+1) a b = F k (a+b) a
bad :: T (F n a b) -> T (a+n*b)
bad x = x

main :: IO ()
main = return ()
