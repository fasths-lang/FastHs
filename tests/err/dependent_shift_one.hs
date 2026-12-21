module Main where
newtype T (n :: Nat) = T Int
bad :: (d>0,e>0) => T n -> T d -> T e -> T k -> T (((n+d*e*k+1)/d)%e) -> T ((n/d)%e)
bad _ _ _ _ x = x

main :: IO ()
main = return ()
