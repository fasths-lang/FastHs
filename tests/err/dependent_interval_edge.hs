module Main where
newtype T (n :: Nat) = T Int
below :: (x < 50000) => T x -> Int
below _ = 1
bad :: (x*x + 17 <= 49999*x + 50017) => T x -> Int
bad a = below a
main :: IO ()
main = return ()
