module Main where
data Poly a = End a | Next (Poly (a,a))
newtype T (x :: Poly Nat) = T Int
bad :: T (Next (Next (End ((1,2),3)))) -> Int
bad _ = 1

main :: IO ()
main = return ()
