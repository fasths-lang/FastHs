module Main where
newtype T (n :: Nat) = T Int

type family Scale (n :: Nat) (a :: Nat) :: Nat where
  Scale 0 x = 0
  Scale 1 x = x
  Scale (k+2) x = 10000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000*Scale (k+1) x

bad :: T a -> T (Scale 3 a) -> T a
bad _ t = t
main :: IO ()
main = return ()
