module Main where
data Slot (s :: Maybe Nat) where
  Off :: Slot Nothing
  Full :: Slot (Just n)
data Foo a = Carries a
bad :: Slot (Carries 2)
bad = Full

main :: IO ()
main = return ()
