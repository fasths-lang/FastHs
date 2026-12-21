module Main where
newtype T (n :: Nat) = T Int

dense :: ((a+b+c+d+e+f+g+h+i)*(a+b+c+d+e+f+g+h+i) <= 9*(a*a+b*b+c*c+d*d+e*e+f*f+g*g+h*h+i*i)) => T a -> T b -> T c -> T d -> T e -> T f -> T g -> T h -> T i -> Int
dense _ _ _ _ _ _ _ _ _ = 1
allNine :: T a -> T b -> T c -> T d -> T e -> T f -> T g -> T h -> T i -> Int
allNine a b c d e f g h i = dense a b c d e f g h i

odd :: (2*x*y*z+y*z <= x*x+y*y*z*z+x) => T x -> T y -> T z -> Int
odd _ _ _ = 2
lattice :: T x -> T y -> T z -> Int
lattice x y z = odd x y z

peak :: (3000000000000000000*x*y <= x*x*x*y*y*y+2000000000000000000000000000) => T x -> T y -> Int
peak _ _ = 4
cubic :: T a -> T b -> Int
cubic a b = peak a b

lim :: (x+y+z<=3000000001) => T x -> T y -> T z -> Int
lim _ _ _ = 8
box :: (1000000000<=x,1000000000<=y,1000000000<=z,x*y*z<=1000000001000000000000000000) => T x -> T y -> T z -> Int
box a b c = lim a b c
v :: T 1
v = T 1
main :: IO ()
main = printInt (allNine v v v v v v v v v + lattice v v v + cubic v v)
