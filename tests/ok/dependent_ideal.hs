module Main where
newtype T (n :: Nat) = T Int

power :: (x*x==y,y*y==z,z*z==w) => T x -> T y -> T z -> T w -> T (x*x*x*x*x*x*x*x)
power _ _ _ p = p
scaled :: (2*x*x==a,3*a*a==b) => T x -> T a -> T b -> T (12*x*x*x*x)
scaled _ _ p = p
bound :: (x*y==a,y*z==b,a*z*z<=k) => T x -> T y -> T z -> T a -> T b -> T k -> Int
bound x _ z _ b k = leq x b z k
leq :: (x*b*z<=k) => T x -> T b -> T z -> T k -> Int
leq _ _ _ _ = 7

value :: T n -> Int
value (T v) = v

main :: IO ()
main = do
  printInt (value (power (T 2 :: T 2) (T 4 :: T 4) (T 16 :: T 16) (T 256 :: T 256)))
  printInt (value (scaled (T 2 :: T 2) (T 8 :: T 8) (T 192 :: T 192)))
  printInt (bound (T 2 :: T 2) (T 3 :: T 3) (T 4 :: T 4) (T 6 :: T 6) (T 12 :: T 12) (T 96 :: T 96))
