module Main where
newtype T (n :: Nat) = T Int
mean :: (4*x*y*z <= x*x*x+y*y*y+z*z*z) => T x -> T y -> T z -> Int
mean _ _ _ = 1
weighted :: (5*x*x*y*y*z <= 2*x*x*x*x*x+2*y*y*y*y*y+z*z*z*z*z) => T x -> T y -> T z -> Int
weighted _ _ _ = 2
test :: T x -> T y -> T z -> Int
test a b c = mean a b c + weighted a b c

main :: IO ()
main = return ()
