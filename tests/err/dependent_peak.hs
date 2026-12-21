module Main where
newtype T (n :: Nat) = T Int
peak :: (3000000000000000000*x*y <= x*x*x*y*y*y+1999999999999999999999999999) => T x -> T y -> Int
peak _ _ = 4
cubic :: T a -> T b -> Int
cubic a b = peak a b

main :: IO ()
main = return ()
