module Main where
data Bush f a = Leaf a | Branch (Bush f (f a))
newtype T (b :: Bush Maybe Nat) = T Int
bad :: T (Branch (Branch (Leaf (Just 3))))
bad = T 1
main :: IO ()
main = return ()
