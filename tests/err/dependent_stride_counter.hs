module Main where
type family F (a :: Nat) (n :: Nat) :: Nat where
  F x 0 = 0
  F x (k + 1) = F x k + (k * x)
newtype T (n :: Nat) = T Int
bad :: T (F w h) -> T (w*h)
bad a = a

main :: IO ()
main = return ()
