module Main where
newtype T (n :: Nat) = T Int
bad :: (x*x == 8*y+1) => T x -> T y -> T 1 -> T 2
bad _ _ v = v

main :: IO ()
main = return ()
