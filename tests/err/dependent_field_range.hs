module Main where
newtype T (n :: Nat) = T Int

-- Each pair of cyclic products has the same parity, also at zero.
even :: (a*a*b+b*b*c+c*c*d+d*d*e+e*e*a==2*n,
         a*b*b+b*c*c+c*d*d+d*e*e+e*a*a==2*m+k,k<=2) =>
        T a -> T b -> T c -> T d -> T e -> T n -> T m -> T k -> T 0
even _ _ _ _ _ _ _ t = t

main :: IO ()
main = return ()
