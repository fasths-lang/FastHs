module Main where
newtype T (n :: Nat) = T Int
type family Ignore (f :: Bool -> Nat) :: Nat where
  Ignore f = 1
bad :: T (Ignore (\x -> x+1)) -> T 1
bad x = x
main :: IO ()
main = return ()
