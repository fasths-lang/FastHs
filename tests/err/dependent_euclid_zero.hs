module Main where
newtype Token (n :: Nat) = T Int
bad :: Token (n % 0) -> Int
bad x = 0

main :: IO ()
main = return ()
