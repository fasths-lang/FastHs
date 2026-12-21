module Main where
data Slot (s :: Maybe Nat) where
  Off :: Slot Nothing
  Full :: Slot (Just n)
bad :: Slot Just
bad = Off

main :: IO ()
main = return ()
