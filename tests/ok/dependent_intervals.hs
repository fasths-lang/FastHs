module Main where
newtype T (n :: Nat) = T Int

below :: (x <= 1000000) => T x -> Int
below _ = 1
large :: (x*x <= 1000000000000) => T x -> Int
large a = below a

bounded :: (x <= 50000) => T x -> Int
bounded _ = 2
quadratic :: (x*x + 17 <= 49999*x + 50017) => T x -> Int
quadratic a = bounded a

ceiling :: (x*y <= 5000) => T x -> T y -> Int
ceiling _ _ = 4
disk :: (x*x + y*y <= 10001) => T x -> T y -> Int
disk x y = ceiling x y

main :: IO ()
main = printInt (universal (T 1 :: T 25) (T 1 :: T 40000) + large (T 0 :: T 1000000) + quadratic (T 0 :: T 50000) + disk (T 0 :: T 50) (T 0 :: T 50))

cube :: (x*x*x + 31250 >= 1875*x) => T x -> Int
cube _ = 8
peak :: (x*x*y*y + 1000001000000 >= 2000001*x*y) => T x -> T y -> Int
peak _ _ = 16
universal :: T x -> T y -> Int
universal x y = cube x + peak x y
