-- Exact integer results. Peak storage depends on the limb counts of
-- intermediate results as well as the final number of decimal digits.
module Math.Combinatorics (factorial, choose, arrangements, fibonacci, catalan) where

import FastPrelude

arrangements :: Int -> Int -> Maybe Integer
arrangements n k =
  if k < 0 || n < 0 then Nothing
  else if k > n then Just 0
  else let go i z = if i == k then z else go (i+1) (z*toInteger (n-i))
       in Just (go 0 1)

factorial :: Int -> Maybe Integer
factorial n = arrangements n n

choose :: Int -> Int -> Maybe Integer
choose n k =
  if n < 0 || k < 0 then Nothing
  else if k > n then Just 0
  else let steps = min k (n-k)
           go i z = if i == steps then z
                    else go (i+1) (quot (z*toInteger (n-i)) (toInteger (i+1)))
       in Just (go 0 1)

-- Fast doubling. At level k the pair holds F(k), F(k+1).
fibonacci :: Int -> Maybe Integer
fibonacci n =
  let pair 0 = (0,1)
      pair k = let (a,b) = pair (quot k 2)
                   u = a*(2*b-a)
                   v = a*a+b*b
               in if even k then (u,v) else (v,u+v)
  in if n < 0 then Nothing else Just (fst (pair n))

catalan :: Int -> Maybe Integer
catalan n =
  if n < 0 || n > quot maxBound 2 then Nothing
  else fmap (\x -> quot x (toInteger n+1)) (choose (2*n) n)
