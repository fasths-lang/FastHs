module Main where
data Bush f a = Leaf a | Branch (Bush f (f a))
type family Depth (t :: Bush Maybe a) :: Nat where
  Depth (Leaf x) = 0
  Depth (Branch r) = Depth r + 1
newtype Tag (b :: Bush Maybe Nat) = T Int
newtype P (n :: Nat) = I Int
ident :: Tag (Branch (Leaf (Just n))) -> Tag (Branch (Leaf (Just (n+0))))
ident t = t
depth :: P (Depth (Branch (Branch (Leaf (Just (Just 3)))))) -> P 2
depth t = t
main :: IO ()
main = do
  let I n = depth (I 42)
      I m = two (Label 0)
  printInt (n+m)

data Both x y = Both x y
data Path f a b = End a b | Go (Path f b (f a b))
type family Steps (p :: Path Both a b) :: Nat where
  Steps (End x y) = 0
  Steps (Go r) = Steps r + 1
newtype Label (p :: Path Both Bool Nat) = Label Int
two :: Label (Go (Go (End (Both True 3) (Both 3 (Both True 3))))) -> P 2
two _ = I 2
