module Main where
data Rose a = Leaf a | Fork (Rose (Maybe a))
newtype Tag (x :: Rose Nat) = T Int
bad :: Tag (Fork (Leaf x)) -> Tag (Leaf x)
bad x = x

main :: IO ()
main = return ()
