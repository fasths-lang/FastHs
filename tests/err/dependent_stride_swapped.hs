module Main where
type family F (a :: Nat) (n :: Nat) (b :: Nat) :: Nat where
  F x 0 z = z
  F x (k + 1) z = F z k x + x
newtype T (n :: Nat) = T Int
bad :: T (F w h b) -> T (b+w*h)
bad a = a

main :: IO ()
main = return ()
