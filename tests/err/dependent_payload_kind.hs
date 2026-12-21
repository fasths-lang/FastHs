module Main where
data Slot (s :: Maybe Nat) where
  Off :: Slot Nothing
  Full :: Slot (Just n)
bad :: forall (x :: Bool). Slot (Just x)
bad = Full

main :: IO ()
main = return ()
