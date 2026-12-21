module Main where
import Data.Sized

data Tree a = Leaf a | Fork (Tree a) a (Tree a)
type family Total (t :: Tree Nat) :: Nat where
  Total (Leaf n) = n
  Total (Fork l n r) = Total l + n + Total r

type family SumList (xs :: [Nat]) :: Nat where
  SumList [] = 0
  SumList (x : xs) = x + SumList xs

type family Flatten (v :: Maybe (Maybe Nat)) :: Maybe Nat where
  Flatten Nothing = Nothing
  Flatten (Just x) = x

type family Weight (m :: Maybe Nat) :: Nat where
  Weight Nothing = 0
  Weight (Just n) = n

type family Rows (x :: Nat) (y :: Nat) :: Nat where
  Rows 0 0 = 0
  Rows 0 (j + 1) = 1 + Rows 0 j
  Rows (i + 1) j = 1 + Rows i (j + 1)

type family Even (x :: Nat) :: Bool where
  Even 0 = True
  Even (i + 1) = Odd i

type family Odd (x :: Nat) :: Bool where
  Odd 0 = False
  Odd (i + 1) = Even i

data Stack (xs :: [Nat]) where
  Empty :: Stack []
  Push :: Vec n Int -> Stack xs -> Stack (n : xs)

top :: Stack (n : xs) -> Vec n Int
top (Push x rest) = x

stack :: Stack [3,2]
stack = Push (tabulate 3 finInt) (Push (tabulate 2 finInt) Empty)

newtype Flag (b :: Bool) = Flag Int
parity :: Flag (Even 8) -> Flag True
parity x = x

newtype Mark (x :: Tree Nat) = Mk Int
same :: Mark (Fork (Leaf n) 4 r) -> Mark (Fork (Leaf (n+0)) 4 r)
same x = x

tree :: Vec (Total (Fork (Leaf 1) 2 (Leaf 3))) Int -> Vec (SumList [1,2,3]) Int
tree x = x

depth :: Vec (Rows 2 2) Int -> Vec (Weight (Flatten (Just (Just 6)))) Int
depth x = x

main :: IO ()
main = withRegion 65536 $ do
  printInt (index (top stack) (fin 3 2))
  printInt (sizeInt (sizeOf (depth (tree (tabulate 6 finInt)))))
