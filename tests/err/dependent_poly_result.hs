module Main where
data Nest a = End a | Next (Nest [a])
type family Leak (t :: Nest a) :: Nest b where
  Leak x = x

main :: IO ()
main = return ()
