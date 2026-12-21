module Main where
newtype T (n :: Nat) = T Int

type family Jump (n :: Nat) :: Nat where
  Jump 0 = 2
  Jump 1 = 5
  Jump (k+2) = Jump k + (k+2)
type family Three (n :: Nat) (c :: Nat) :: Nat where
  Three 0 c = 7
  Three 1 c = 1
  Three 2 c = 9
  Three (k+3) c = c + Three k c
type family Tri (n :: Nat) :: Nat where
  Tri 0 = 0
  Tri (i+1) = Tri i + (i+1)
type family Tetra (n :: Nat) :: Nat where
  Tetra 0 = 0
  Tetra (i+1) = Tetra i + Tri (i+1)
type family Four (n :: Nat) :: Nat where
  Four 0 = 0
  Four (i+1) = Tetra (i+1) + Four i

type family Base (n :: Nat) :: Nat where
  Base 0 = 3
  Base (i+1) = Base i + (i+1)
type family Combo (n :: Nat) :: Nat where
  Combo 0 = 5
  Combo (i+1) = Combo i + (2 * Base (i+1) + Tri (i+1))

combined :: T n -> T (Combo n) -> T (5 + 6*n + 3*(n*(n+1)*(n+2)/6))
combined _ x = x
large :: T (Four 1000) -> T 41917125250
large x = x
stride :: T n -> T (Jump n) -> T (2 + 3*(n%2) + 2*((n/2)*(n/2+1)/2) + n%2*(n/2))
stride _ x = x
odd :: T (Jump (2*k+1)) -> T (5+2*(k*(k+1)/2)+k)
odd x = x
choice :: T c -> T (Three (3*n+1) c) -> T (1+c*n)
choice _ x = x
four :: T n -> T (Four n) -> T (n*(n+1)*(n+2)*(n+3)/24)
four _ x = x
value :: T n -> Int
value (T n) = n
jump7 :: T (Jump 7)
jump7 = T 20
four5 :: T (Four 5)
four5 = T 70
seven :: T 7
seven = T 7
five :: T 5
five = T 5
main :: IO ()
main = do
  printInt (value (stride seven jump7))
  printInt (value (four five four5))
  printInt (value (large (T 8)))
  printInt (value (combined five (T 140)))
