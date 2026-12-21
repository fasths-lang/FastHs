module Main where
newtype Token (n :: Nat) = T Int
bad :: (1000 <= n, n <= 1002) => Token n -> Token (n*n+1001000) -> Token (2001*n)
bad _ x = x

main :: IO ()
main = return ()
