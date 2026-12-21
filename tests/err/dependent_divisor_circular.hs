module Main where
newtype T (n :: Nat) = T Int
bad :: (n%d < d) => T d -> T n -> Int
bad _ _ = 1

main :: IO ()
main = return ()
