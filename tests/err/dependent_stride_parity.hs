module Main where
newtype T (n :: Nat) = T Int
type family Jump (n :: Nat) :: Nat where
  Jump 0 = 2
  Jump 1 = 5
  Jump (i+2) = Jump i + 2
bad :: T (Jump (2*n+1)) -> T (2+2*n)
bad x = x

main :: IO ()
main = return ()
