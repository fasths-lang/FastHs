module Main where
newtype T (n :: Nat) = T Int
scaled :: (2*x*x==a,3*a*a==b) => T x -> T a -> T b -> T (11*x*x*x*x)
scaled _ _ p = p
main :: IO ()
main = return ()
