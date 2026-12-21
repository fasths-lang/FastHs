module Main where
newtype T (n :: Nat) = T Int
atMost :: (x+y+z<=2*d) => T x -> T y -> T z -> T d -> Int
atMost _ _ _ _ = 1
zero :: (x*y*z==0,x<=d,y<=d) => T x -> T y -> T z -> T d -> Int
zero a b c d = atMost a b c d
main :: IO ()
main = return ()
