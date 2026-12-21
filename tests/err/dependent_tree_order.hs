module Main where
data Tree a = Leaf a | Fork (Tree a) a (Tree a)
newtype Tag (x :: Tree Nat) = T Int
bad :: Tag (Fork l 5 r) -> Tag (Fork r 5 l)
bad x = x

main :: IO ()
main = return ()
