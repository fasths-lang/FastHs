module Main where
newtype Token (n :: Nat) = T Int
bad :: Token (n%4) -> Token (m%4)
bad x = x

main :: IO ()
main = return ()
