module Main where
newtype T (n :: Nat) = T Int
lower :: (1000000000002<=a*b) => T a -> T b -> Int
lower _ _ = 8
inverse :: (1000000000000000000000000000000000000 < a*a*a*b*b*b) => T a -> T b -> Int
inverse a b = lower a b

main :: IO ()
main = return ()
