module Main where
data Bush f a = Leaf a | Branch (Bush f (f a))
data Shell h f a = Done (f a) (h f a) | More (Shell h f (h f a))
data Pair a b = Pair a b
newtype Label (t :: Shell Pair Maybe Nat) = T Int
main :: IO ()
main = return ()
