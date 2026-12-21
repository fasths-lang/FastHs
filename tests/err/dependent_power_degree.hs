module Main where
newtype T (n :: Nat) = T Int
claim :: (x*x*x*x <= y*y*y) => T x -> T y -> Int
claim _ _ = 1
bad :: (x<=y) => T x -> T y -> Int
bad x y = claim x y

main :: IO ()
main = return ()
