module Main where
newtype T (n :: Nat) = T Int
bad :: (d>0) => T d -> T n -> T (n/(n%d)) -> Int
bad _ _ _ = 0

main :: IO ()
main = return ()
