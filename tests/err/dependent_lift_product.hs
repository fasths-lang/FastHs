module Main where
newtype T (n :: Nat) = T Int
need :: (x*x*x*x<z) => T x -> T z -> Int
need _ _ = 1
bad :: (x*x<=y,y*y<=z) => T x -> T y -> T z -> Int
bad x _ z = need x z

main :: IO ()
main = return ()
