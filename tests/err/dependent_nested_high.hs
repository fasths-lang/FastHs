module Main where
newtype T (n :: Nat) = T Int
bad :: (d>0,e>0) => T d -> T e -> T n -> T ((n%(d*e))/e) -> T ((n/d)%e)
bad _ _ _ x = x

main :: IO ()
main = return ()
