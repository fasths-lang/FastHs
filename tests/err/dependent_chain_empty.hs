module Main where
data Tag (n :: Nat) where
  Zero :: Tag 0
bad :: Tag 0 -> Int
bad t = case t of {}
main :: IO ()
main = return ()
