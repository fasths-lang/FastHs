module Main where
newtype T (n :: Nat) = T Int
wrong :: (2*n*m + n + 1 <= n*n + m*m + m) => T n -> T m -> Int
wrong _ _ = 1
bad :: T n -> T m -> Int
bad a b = wrong a b

main :: IO ()
main = return ()
