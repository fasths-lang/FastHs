module Main where
data Tree a = Leaf a | Node (Tree a) (Tree a)
type family Size (t :: Tree Nat) :: Nat where
  Size (Leaf n) = 1
  Size (Node l) = Size l

main :: IO ()
main = return ()
