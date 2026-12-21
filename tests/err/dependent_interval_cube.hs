module Main where
newtype T (n :: Nat) = T Int
allNat :: (x*x*x + 31249 >= 1875*x) => T x -> Int
allNat _ = 1
accept :: T x -> Int
accept x = allNat x
main :: IO ()
main = return ()
