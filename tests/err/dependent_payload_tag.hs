module Main where
data Side a = L a | R a
newtype Mark (x :: Side Nat) = Mk Int
bad :: Mark (L a) -> Mark (R b)
bad x = x

main :: IO ()
main = return ()
