module Main where

data Box a = Box a
data Nest a = End a | Next (Nest (Box [Maybe a]))
data Bush a = NilB | More a (Bush (Bush a))

data Poly a = X a | P (Poly (a,a))
newtype U (x :: Poly Nat) = Mk Int
newtype Mark (t :: Nest Nat) = M Int
newtype T (n :: Nat) = T Int
value :: T n -> Int
value (T i) = i

type family Depth (t :: Nest a) :: Nat where
  Depth (End x) = 0
  Depth (Next r) = 1 + Depth r

type family Count (b :: Bush a) :: Nat where
  Count NilB = 0
  Count (More x r) = Count r + 1

type family Levels (p :: Poly k) :: Nat where
  Levels (X item) = 0
  Levels (P rest) = 1 + Levels rest

type family SumPair (p :: (Nat,Nat)) :: Nat where
  SumPair (a,b) = a+b

paired :: U (P (P (X ((1,2),(3,n))))) -> U (P (P (X ((1,2),(3,n+0)))))
paired x = x
level :: T (Levels (P (P (X ((1,2),(3,4)))))) -> T (SumPair (1,1))
level x = x

grow :: Mark (Next (Next (End (Box [Just (Box [Just n])])))) ->
        Mark (Next (Next (End (Box [Just (Box [Just (n+0)])]))))
grow v = v

depth :: T (Depth (Next (Next (End (Box [Just (Box [Just 7])]))))) -> T 2
depth x = x
count :: T (Count (More 1 (More (More 2 NilB) NilB))) -> T 2
count x = x

main :: IO ()
main = do
  printInt (value (depth (T 2)))
  printInt (value (count (T 2)))
