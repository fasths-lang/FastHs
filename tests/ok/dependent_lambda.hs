module Main where
newtype T (n :: Nat) = T Int
type family Apply (f :: a -> b) (x :: a) :: b where
  Apply f x = f x
type family Twice (f :: Nat -> Nat) (x :: Nat) :: Nat where
  Twice f x = f (f x)
type family Capture (n :: Nat) :: Nat -> Nat where
  Capture n = (\x -> n+x)
type family Lift (f :: (Nat -> Nat) -> Nat -> Nat) (n :: Nat) :: Nat where
  Lift f n = f (\x -> x+n) n
type family On (b :: Bool) :: Nat where
  On True = 7
  On False = 1
type family Fold (op :: Nat -> Nat -> Nat) (unit :: Nat) (xs :: [Nat]) :: Nat where
  Fold op z [] = z
  Fold op z (x:xs) = op x (Fold op z xs)
direct :: T ((\x y -> x*x+y) n 3) -> T (n*n+3)
direct t = t
nested :: T (Twice (\n -> Apply (\x -> x+n) n) n) -> T (4*n)
nested t = t
lexical :: T (Twice (Capture x) 2) -> T (2+2*x)
lexical t = t
higher :: T (Lift (\g y -> g (g y)) n) -> T (3*n)
higher t = t
boolean :: T (Apply (\b -> On b) True) -> T 7
boolean t = t
fold :: T (Fold (\x y -> x*x+y) 0 [1,2,3]) -> T 14
fold t = t
value :: T n -> Int
value (T v) = v
main :: IO ()
main = printInt (value (boolean (T 11))+value (fold (T 5)))
