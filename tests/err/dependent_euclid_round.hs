module Main where
newtype Token (n :: Nat) = T Int
bad :: Token n -> Token ((n / 4) * 4)
bad x = x

main :: IO ()
main = return ()
