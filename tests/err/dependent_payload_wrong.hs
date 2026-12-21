module Main where
data Slot (s :: Maybe Nat) where
  Off :: Slot Nothing
  Full :: Slot (Just n)
bad :: Slot (Just 2) -> Slot (Just 3)
bad x = x

main :: IO ()
main = return ()
