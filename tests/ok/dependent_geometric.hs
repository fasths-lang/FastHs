module Main where
newtype T (n :: Nat) = T Int
mean :: (3*x*y*z <= x*x*x+y*y*y+z*z*z) => T x -> T y -> T z -> Int
mean _ _ _ = 1
weighted :: (5*x*x*y*y*z <= 2*x*x*x*x*x+2*y*y*y*y*y+z*z*z*z*z) => T x -> T y -> T z -> Int
weighted _ _ _ = 2
test :: T x -> T y -> T z -> Int
test a b c = mean a b c + weighted a b c

upper :: (a*b<=1000000000000) => T a -> T b -> Int
upper _ _ = 4
power :: (a*a*a*b*b*b < 1000000000000000000000000000000000001) => T a -> T b -> Int
power a b = upper a b
lower :: (1000000000001<=a*b) => T a -> T b -> Int
lower _ _ = 8
inverse :: (1000000000000000000000000000000000000 < a*a*a*b*b*b) => T a -> T b -> Int
inverse a b = lower a b

atMost :: (x+y+z<=2*d) => T x -> T y -> T z -> T d -> Int
atMost _ _ _ _ = 16
zero :: (x*y*z==0,x<=d,y<=d,z<=d) => T x -> T y -> T z -> T d -> Int
zero a b c d = atMost a b c d

v :: T 1
v = T 1
large :: T 1000000000001
large = T 2
empty :: T 0
empty = T 0
main :: IO ()
main = printInt (test v v v + power v v + inverse v large + zero empty v v v)
