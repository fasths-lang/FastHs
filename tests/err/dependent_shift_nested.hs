module Main where
newtype T (n :: Nat) = T Int
bad :: (b>0) => T x -> T a -> T b -> T m -> T ((x+m*(a%b+2))%(a%b+1)) -> T (x%(a%b+1))
bad _ _ _ _ v = v

main :: IO ()
main = return ()
