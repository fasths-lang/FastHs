module Main where
newtype T (n :: Nat) = T Int
bad :: (2000 <= n + m, n + m <= 2004, n == m) => T n -> T m -> T (n*n+1001000) -> T (2001*n)
bad _ _ v = v

main :: IO ()
main = return ()
