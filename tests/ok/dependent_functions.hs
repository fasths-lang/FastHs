module Main where
newtype T (n :: Nat) = T Int
type family Add (a :: Nat) (x :: Nat) :: Nat where
  Add a x = a+x
type family Twice (f :: Nat -> Nat) (n :: Nat) :: Nat where
  Twice f n = f (f n)
type family Lift (h :: (Nat -> Nat) -> Nat -> Nat) (g :: Nat -> Nat) (n :: Nat) :: Nat where
  Lift h g x = h g (h g x)
type family Shift (n :: Nat) :: Nat -> Nat where
  Shift n = Add n
type family Fold (op :: Nat -> Nat -> Nat) (unit :: Nat) (xs :: [Nat]) :: Nat where
  Fold op z [] = z
  Fold op z (x:xs) = op x (Fold op z xs)
type family Iterate (f :: Nat -> Nat) (n :: Nat) (x :: Nat) :: Nat where
  Iterate f 0 x = x
  Iterate f (k+1) x = f (Iterate f k x)

higher :: T (Lift Twice (Shift 3) n) -> T (n+12)
higher t = t
sumList :: T (Fold Add 0 [1,2,3,4]) -> T 10
sumList t = t
apply :: T (Iterate (Twice (Add 2)) 5 n) -> T (20+n)
apply t = t
direct :: T (Shift 3 4) -> T 7
direct t = t
type family Flag (b :: Bool) :: Nat where
  Flag True = 5
  Flag False = 1
type family OnTrue (f :: Bool -> Nat) :: Nat where
  OnTrue f = f True
callback :: T (OnTrue Flag) -> T 5
callback t = t

type family Apply (f :: a -> b) (x :: a) :: b where
  Apply f x = f x
type family Compose (f :: b -> c) (g :: a -> b) (x :: a) :: c where
  Compose f g x = f (g x)
type family Flip (b :: Bool) :: Bool where
  Flip True = False
  Flip False = True
type family Inc (x :: Nat) :: Nat where
  Inc x = x+1
test :: T (Apply Flag True) -> T 5
test x = x
both :: T (Compose Flag Flip True) -> T 1
both t = t
lifted :: T (Apply (Apply Twice Inc) 3) -> T 5
lifted x = x

main :: IO ()
main = do
  let T n = sumList (T 42)
  printInt n
