module Main where
newtype T (n :: Nat) = T Int

-- Each pair of cyclic products has the same parity, also at zero.
even :: (a*a*b+b*b*c+c*c*d+d*d*e+e*e*a==2*n,
         a*b*b+b*c*c+c*d*d+d*e*e+e*a*a==2*m+k,k<=1) =>
        T a -> T b -> T c -> T d -> T e -> T n -> T m -> T k -> T 0
even _ _ _ _ _ _ _ t = t

third :: (a*a*a+b*b*b+c*c*c+d*d*d==3*n,
          a+b+c+d==3*m+k,k<=2) =>
         T a -> T b -> T c -> T d -> T n -> T m -> T k -> T 0
third _ _ _ _ _ _ t = t
value :: T n -> Int
value (T v) = v

main :: IO ()
main = do
  printInt (value (even (T 0 :: T 0) (T 1 :: T 1) (T 1 :: T 1) (T 1 :: T 1) (T 0 :: T 0)
                        (T 1 :: T 1) (T 1 :: T 1) (T 9 :: T 0)))
  printInt (value (third (T 0 :: T 0) (T 1 :: T 1) (T 1 :: T 1) (T 1 :: T 1)
                         (T 1 :: T 1) (T 1 :: T 1) (T 3 :: T 0)))
