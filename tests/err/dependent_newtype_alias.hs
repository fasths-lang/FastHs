module Main where
newtype Token (n :: Nat) = Token Int
bad :: Token 1 -> Token 2
bad x = id x

main :: IO ()
main = return ()
