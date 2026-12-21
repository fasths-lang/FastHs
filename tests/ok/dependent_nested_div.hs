module Main where
newtype T (n :: Nat) = T Int
value :: T n -> Int
value (T i) = i

quotients :: (d>0,e>0) => T d -> T e -> T n -> T ((n/d)/e) -> T (n/(d*e))
quotients _ _ _ x = x
digit :: (d>0,e>0) => T d -> T e -> T n -> T (d*((n/d)%e)+n%d) -> T (n%(d*e))
digit _ _ _ x = x
wrap :: (d>0,e>0) => T d -> T e -> T n -> T ((n%(e*d))%d) -> T (n%d)
wrap _ _ _ x = x
zero :: (d>0) => T d -> T n -> T ((n%d)/d) -> T 0
zero _ _ x = x
three :: T n -> T a -> T b -> T c -> T (((n/(a+1))/(b+1))/(c+1)) -> T (n/((c+1)*(a+1)*(b+1)))
three _ _ _ _ x = x
high :: (d>0,e>0) => T d -> T e -> T n -> T ((n%(d*e))/d) -> T ((n/d)%e)
high _ _ _ x = x

digitHi :: T n -> T d -> T e -> T ((n/(d+1))%(e+1)) -> T ((n%((d+1)*(e+1)))/(d+1))
digitHi _ _ _ x = x
digitLo :: T n -> T d -> T e -> T ((n%((e+1)*(d+1)))%(d+1)) -> T (n%(d+1))
digitLo _ _ _ x = x
overlap :: T n -> T d -> T ((n%((d+1)*(d+1)))/(d+1)) -> T ((n/(d+1))%(d+1))
overlap _ _ x = x

bounded :: (d>0,e>0,(n/d)%e<e,(n/d)/e<=n/d) => T d -> T e -> T n -> Int
bounded _ _ _ = 1
proof :: (d>0,e>0) => T d -> T e -> T n -> Int
proof d e n = bounded d e n
radix :: (d>0) => T n -> T d -> T x -> T (x%((n%d)+1)+((n%d)+1)*(x/((n%d)+1)))
radix _ _ x = x

d :: T 3
d = T 3
e :: T 4
e = T 4
n :: T 43
n = T 43

main :: IO ()
main = do
  printInt (value (quotients d e n (T 3)))
  printInt (value (digit d e n (T 7)))
  printInt (value (high d e n (T 2)))
  printInt (value (wrap d e n (T 1)))
