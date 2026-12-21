module Main where
newtype T (n :: Nat) = T Int
bad :: (d>0) => T d -> T e -> T n -> T ((n/d)/e) -> Int
bad _ _ _ _ = 1

main :: IO ()
main = return ()
