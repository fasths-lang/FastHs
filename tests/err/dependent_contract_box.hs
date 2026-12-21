module Main where
newtype T (n :: Nat) = T Int
lim :: (x+y+z<=3000000000) => T x -> T y -> T z -> Int
lim _ _ _ = 8
box :: (1000000000<=x,1000000000<=y,1000000000<=z,x*y*z<=1000000001000000000000000000) => T x -> T y -> T z -> Int
box a b c = lim a b c
main :: IO ()
main = return ()
