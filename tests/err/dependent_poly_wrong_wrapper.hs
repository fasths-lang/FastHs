module Main where
data Outer a = Wrap a
data Nest a = End a | Next (Nest (Outer [a]))
newtype T (k :: Nest Nat) = T Int
bad :: T (Next (End (Just [1]))) -> Int
bad _ = 0

main :: IO ()
main = return ()
