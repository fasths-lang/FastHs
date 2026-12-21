module Main where
newtype T (n :: Nat) = T Int
bad :: T d -> T (0 * (n/d)) -> Int
bad _ _ = 1

main :: IO ()
main = return ()
