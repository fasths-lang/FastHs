module Main where
newtype T (n :: Nat) = T Int
f :: T ((\x -> x+1) 3) -> T 4
f x = x
value :: T n -> Int
value (T v) = v

main :: IO ()
main = printInt (value (f (T 4)))
