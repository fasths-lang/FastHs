module Main where
data Slot (s :: Maybe Nat) where
  Off :: Slot Nothing
  Full :: Slot (Just n)
bad :: Slot (Just 1 2)
bad = Full

main :: IO ()
main = return ()
