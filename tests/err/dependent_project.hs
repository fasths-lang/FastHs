module Main where
newtype T (n :: Nat) = T Int
odd :: (2*x*y*z+2*y*z <= x*x+y*y*z*z+x) => T x -> T y -> T z -> Int
odd _ _ _ = 2
lattice :: T x -> T y -> T z -> Int
lattice x y z = odd x y z

main :: IO ()
main = return ()
