module Main where
newtype Token (n :: Nat) = T Int
bad :: Token (n / m) -> Int
bad x = 0

main :: IO ()
main = return ()
