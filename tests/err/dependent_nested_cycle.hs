module Main where
type family F (xs :: [Nat]) :: Nat where
  F [] = 0
  F (x : []) = 1
  F (x : y : ys) = F (x : y : ys)

main :: IO ()
main = return ()
