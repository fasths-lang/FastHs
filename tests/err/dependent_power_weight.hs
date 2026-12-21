module Main where
newtype T (n :: Nat) = T Int
claim :: (7*x*y <= 2*x*x+5*y*y) => T x -> T y -> Int
claim _ _ = 1
bad :: T x -> T y -> Int
bad x y = claim x y

main :: IO ()
main = return ()
