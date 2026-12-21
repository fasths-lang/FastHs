module Main where
newtype T (n :: Nat) = T Int
type family Both (p :: (k,k)) :: Nat where
  Both (x,y) = 0
bad :: T (Both (3,True)) -> T 0
bad x = x

main :: IO ()
main = return ()
