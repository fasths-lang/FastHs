module Main where
type family F (p :: (Nat,Bool)) :: Nat where
  F (x,y) = y

main :: IO ()
main = return ()
