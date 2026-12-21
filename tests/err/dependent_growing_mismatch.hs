module Main where
data Nest a = Tip a | Deep (Nest [a])
newtype Tag (x :: Nest Nat) = T Int
bad :: Tag (Deep (Tip [1,2])) -> Tag (Deep (Tip [2,1]))
bad x = x

main :: IO ()
main = return ()
