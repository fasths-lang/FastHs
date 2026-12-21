module Main where
newtype T (n :: Nat) = T Int
bad :: (d>0) => T d -> T (n%e) -> T 0
bad _ _ = T 0

main :: IO ()
main = return ()
