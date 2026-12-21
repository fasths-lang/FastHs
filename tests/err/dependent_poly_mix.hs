module Main where
data Nest a = End a | Next (Nest [a])
type family Both (t :: Nest a) (s :: Nest a) :: Nat where
  Both (End x) other = 0
  Both (Next child) other = Both child other

main :: IO ()
main = return ()
