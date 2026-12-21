module Main where
type family Loop (xs :: [Nat]) :: Nat where
  Loop [] = 0
  Loop (n : ns) = Loop (n : ns)

main :: IO ()
main = return ()
