module Main where
data Tree a = Leaf a | Node (Tree a) (Tree a)
type family TreeOf (n :: Nat) :: Tree Nat where
  TreeOf 0 = Leaf 0
  TreeOf (i + 1) = Double (TreeOf i)
type family Double (t :: Tree Nat) :: Tree Nat where
  Double t = Node t t
newtype Tag (x :: Tree Nat) = T Int
bad :: Tag (TreeOf 12)
bad = T 0

main :: IO ()
main = return ()
