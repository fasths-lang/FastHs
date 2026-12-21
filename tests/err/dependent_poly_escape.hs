module Main where
data Nest a = End a | Next (Nest [a])
type family Leak (t :: Nest a) :: Nat where
  Leak (End x) = x
  Leak (Next child) = Leak child

main :: IO ()
main = return ()
