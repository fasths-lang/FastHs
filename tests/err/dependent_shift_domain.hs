module Main where
newtype T (n :: Nat) = T Int
bad :: T n -> T d -> T m -> T ((n+d*m)/d) -> T (m+n/d)
bad _ _ _ x = x

main :: IO ()
main = return ()
