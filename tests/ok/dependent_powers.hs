module Main where
newtype T (n :: Nat) = T Int

square :: (6*x*y <= 2*x*x+5*y*y) => T x -> T y -> Int
square _ _ = 1
fourth :: (2*a*a*b*b <= a*a*a*a+b*b*b*b) => T a -> T b -> Int
fourth _ _ = 2
higher :: (x*x*x*x*x <= y*y*y*y*y) => T x -> T y -> Int
higher _ _ = 4
root :: (x<y) => T x -> T y -> Int
root _ _ = 8
up :: (x<=y) => T x -> T y -> Int
up a b = square a b + fourth a b + higher a b
down :: (x*x*x<y*y*y) => T x -> T y -> Int
down a b = root a b

a :: T 2
a = T 2
b :: T 4
b = T 4
main :: IO ()
main = printInt (up a b + down a b)
