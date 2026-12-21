module Main where
data Nest a = End a | Next (Nest [a])
type family Loop (t :: Nest a) :: Nat where
  Loop (End x) = 0
  Loop (Next child) = Loop (Next child)

main :: IO ()
main = return ()
