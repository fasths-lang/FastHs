module Main where
type family F (xs :: [Nat]) :: Nat where
  F [] = 0
  F (x : []) = 1
  F (x : x : ys) = x

main :: IO ()
main = return ()
