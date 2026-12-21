module Main where
newtype T (n :: Nat) = T Int

unreachable :: (x*x == 8*y+3) => T x -> T y -> T 1 -> T 2
unreachable _ _ v = v
chain :: (x*x*x*x<=z) => T x -> T z -> Int
chain _ _ = 1
proof :: (x*x<=y,y*y<=z) => T x -> T y -> T z -> Int
proof x _ z = chain x z
power :: (x*y*z<=a*z) => T x -> T y -> T z -> T a -> Int
power _ _ _ _ = 2
scaled :: (x*y<=a) => T x -> T y -> T z -> T a -> Int
scaled x y z a = power x y z a
shifted :: T n -> T d -> T m -> T ((n+(d+1)*m)/(d+1)) -> T (m+n/(d+1))
shifted _ _ _ x = x
high :: (d>0,e>0) => T n -> T d -> T e -> T k -> T (((n+d*e*k)/d)%e) -> T ((n/d)%e)
high _ _ _ _ x = x
variable :: (b>0) => T x -> T a -> T b -> T m -> T ((x+m*(a%b+1))%(a%b+1)) -> T (x%(a%b+1))
variable _ _ _ _ v = v
nested :: (b>0) => T x -> T a -> T b -> T m -> T ((x+m*(a/b+1))/(a/b+1)) -> T (x/(a/b+1)+m)
nested _ _ _ _ v = v

two :: T 2
two = T 2
four :: T 4
four = T 4
big :: T 16
big = T 16
main :: IO ()
main = do
  printInt (proof two four big)
  printInt (scaled two two four four)
