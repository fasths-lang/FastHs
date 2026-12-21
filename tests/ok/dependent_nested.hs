module Main where
import Data.Sized

type family Number (x :: Maybe (Maybe Nat)) :: Nat where
  Number Nothing = 0
  Number (Just Nothing) = 1
  Number (Just (Just 0)) = 2
  Number (Just (Just (k + 1))) = k + 3

type family Pairs (xs :: [Nat]) :: Nat where
  Pairs [] = 0
  Pairs (x : []) = 0
  Pairs (x : y : rest) = 1 + Pairs rest

data Tree a = Leaf a | Node (Tree a) (Tree a)
type family Leftmost (t :: Tree Nat) :: Nat where
  Leftmost (Leaf x) = x
  Leftmost (Node (Leaf x) y) = x
  Leftmost (Node (Node l r) y) = Leftmost l

type family Cost (w :: Nat) (h :: Nat) (b :: Nat) :: Nat where
  Cost x 0 z = z
  Cost x (k + 1) z = (x * 2 + 1) + Cost x k z

newtype T (n :: Nat) = T Int
cost :: T (Cost w h b) -> T (b + (2*w+1)*h)
cost x = x

number :: Vec (Number (Just (Just 3))) Int -> Vec 5 Int
number x = x
tree :: Vec (Leftmost (Node (Node (Leaf 2) (Leaf 4)) (Leaf 7))) Int -> Vec (Pairs [0,1,2,3,4]) Int
tree x = x

main :: IO ()
main = withRegion 65536 $ do
  printInt (index (number (tabulate 5 finInt)) (fin 5 4))
  printInt (sizeInt (sizeOf (tree (tabulate 2 finInt))))
