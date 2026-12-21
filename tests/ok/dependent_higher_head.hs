module Main where
data Bush f a = Leaf a | Branch (Bush f (f a))
data Shell h f a = Done (f a) (h f a) | More (Shell h f (h f a))
data Pair a b = Pair a b
newtype Label (t :: Shell Bush Maybe Nat) = T Int
newtype Mark (t :: Bush (Pair Bool) Nat) = P Int
newtype Nest (t :: Bush (Bush Maybe) Nat) = N Int
newtype Count (n :: Nat) = C Int
type family Depth (s :: Shell Bush Maybe a) :: Nat where
  Depth (Done x y) = 0
  Depth (More r) = 1 + Depth r
type family Height (s :: Bush (Bush Maybe) a) :: Nat where
  Height (Leaf x) = 0
  Height (Branch r) = Height r + 1
nested :: Nest (Branch (Leaf (Branch (Leaf (Just 3))))) -> Count 1
nested (N i) = C i
partial :: Mark (Branch (Leaf (Pair True n))) -> Mark (Branch (Leaf (Pair True (n+0))))
partial t = t
higher :: Label (More (Done (Just (Leaf n)) (Leaf (Leaf n)))) -> Label (More (Done (Just (Leaf (n+0))) (Leaf (Leaf n))))
higher t = t
depth :: Count (Depth (More (Done (Just (Leaf 1)) (Leaf (Leaf 2))))) -> Count (Height (Branch (Leaf (Leaf 4))))
depth t = t
main :: IO ()
main = do
  let C x = depth (nested (N 3))
  printInt x
