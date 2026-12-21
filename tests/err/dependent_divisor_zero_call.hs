module Main where
newtype T (n :: Nat) = T Int
divide :: (d > 0) => T d -> T n -> T (n/d)
divide _ _ = T 1
zero :: T 0
zero = T 0
bad :: T 1 -> T 3
bad x = divide zero x

main :: IO ()
main = return ()
