module Main where
type family F (x :: Maybe (Maybe Nat)) :: Nat where
  F Nothing = 0
  F (Just Nothing) = 1
  F (Just (Just (n + 1))) = n

main :: IO ()
main = return ()
