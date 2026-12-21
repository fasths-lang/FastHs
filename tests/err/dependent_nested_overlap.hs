module Main where
type family F (x :: Maybe (Maybe Nat)) :: Nat where
  F Nothing = 0
  F (Just x) = 1
  F (Just Nothing) = 2

main :: IO ()
main = return ()
