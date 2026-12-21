module Main where
newtype Token (n :: Nat) = T Int
bad :: ((n-1) / 2 >= 0) => Token n -> Int
bad x = 0

main :: IO ()
main = return ()
