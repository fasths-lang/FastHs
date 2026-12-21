module Main where
newtype Tag (x :: [Nat]) = T Int
bad :: Tag (n : ns) -> Tag [n]
bad x = x

main :: IO ()
main = return ()
