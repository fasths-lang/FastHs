module Main where
data Slot (s :: Maybe Nat) where
  Off :: Slot Nothing
  Full :: Slot (Just n)
bad :: Slot s -> Int
bad Off = 1

main :: IO ()
main = return ()
