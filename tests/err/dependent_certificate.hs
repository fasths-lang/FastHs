module Main where
newtype T (n :: Nat) = T Int
type family Late (n :: Nat) :: Nat where
  Late 0 = 0
  Late 1 = 1
  Late 2 = 4
  Late 3 = 9
  Late 4 = 16
  Late 5 = 25
  Late 6 = 36
  Late (k+7) = Late k * Late k + 1
bad :: T (Late n) -> T (n*n)
bad t = t
main :: IO ()
main = return ()
