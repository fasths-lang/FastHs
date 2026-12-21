module Main where
newtype T (n :: Nat) = T Int
type family F (n :: Nat) (a :: Nat) :: Nat where
  F 0 a = a
  F (k+1) a = F k (a+a)
bad :: T (F n a) -> T (a+n*a)
bad x = x

main :: IO ()
main = return ()
