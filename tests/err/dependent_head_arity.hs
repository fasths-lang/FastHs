module Main where
data Pair a b = Pair a b
data Bush f a = Leaf a | Branch (Bush f (f a))
newtype T (b :: Bush Pair Nat) = T Int
main :: IO ()
main = return ()
