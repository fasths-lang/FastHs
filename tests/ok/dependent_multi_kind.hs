module Main where

data Zig a b = Last a b | More (Zig (Maybe b) (a,[b]))
data Triple a b c = Stop a b c | Rotate (Triple b c [a])
data Poly a = X a | P (Poly (a,[a]))
newtype Tag (t :: Zig Nat Bool) = Z Int
newtype Idx (p :: (Bool,Nat)) = I Int
newtype T (n :: Nat) = T Int
newtype U (x :: Poly Nat) = Mk Int

type family Height (t :: Zig a b) :: Nat where
  Height (Last x y) = 0
  Height (More r) = Height r + 1
type family Turns (t :: Triple a b c) :: Nat where
  Turns (Stop x y z) = 0
  Turns (Rotate r) = 1 + Turns r
type family Flip (p :: (a,b)) :: (b,a) where
  Flip (x,y) = (y,x)
type family Keep (x :: a) :: a where
  Keep x = x
type family Choose (p :: (a,b)) :: a where
  Choose (x,y) = x

grow :: Tag (More (Last (Just True) (n,[False]))) -> Tag (More (Last (Just True) (n+0,[False])))
grow x = x
nested :: U (P (X (n,[3]))) -> U (P (X (n+0,[3])))
nested x = x
flipped :: Idx (Flip (4,True)) -> Idx (True,4)
flipped x = x
pick :: T (Choose (Keep (7,False))) -> T 7
pick x = x
first :: T (Height (More (Last (Just True) (3,[False])))) -> Int
first (T n) = n
turns :: T (Turns (Rotate (Rotate (Stop True [4] [False])))) -> T 2
turns x = x
value :: T n -> Int
value (T i) = i
main :: IO ()
main = do
  printInt (first (T 1))
  printInt (value (turns (T 2)))
  printInt (value (pick (T 7)))
