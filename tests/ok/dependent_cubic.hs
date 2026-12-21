module Main where
newtype T (n :: Nat) = T Int
value :: T n -> Int
value (T x) = x

type family Cubes (n :: Nat) :: Nat where
  Cubes 0 = 0
  Cubes (k+1) = Cubes k + (k+1)*(k+1)*(k+1)
type family Work (n :: Nat) (d :: Nat) :: Nat where
  Work 0 d = 2
  Work (k+1) d = (k+1+d)*(k+1+d) + Work k d
type family Fold (n :: Nat) (a :: Nat) (d :: Nat) :: Nat where
  Fold 0 a d = 2*a
  Fold (k+1) a d = Fold k (a + d*(k+1)) d

cubes :: T (Cubes n) -> T ((n*(n+1)/2)*(n*(n+1)/2))
cubes v = v
work :: T (Work n d) -> T (2+n*(n+1)*(2*n+1)/6+2*d*(n*(n+1)/2)+n*d*d)
work v = v
folded :: T (Fold n a d) -> T (2*(a+d*(n*(n+1)/2)))
folded v = v
ok :: T (Cubes 5) -> T 225
ok v = v
cost :: T (Fold 4 3 2) -> T 46
cost v = v
main :: IO ()
main = do
  printInt (value (ok (T 225)))
  printInt (value (cost (T 46)))
