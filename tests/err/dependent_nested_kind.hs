module Main where
type family F (x :: Maybe (Maybe Nat)) :: Nat where
  F Nothing = 0
  F (Just Nothing) = 1
  F (Just (Just 'False)) = 2

main :: IO ()
main = return ()
