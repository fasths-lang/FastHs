module Main where
newtype T (n :: Nat) = T Int
bad :: (d>0) => T d -> T n -> T (d*(n/d))
bad _ x = x

main :: IO ()
main = return ()
