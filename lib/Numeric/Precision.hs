-- Rational linear systems. An approximate result is accepted only with
-- an exact infinity-norm forward error certificate for the original data.
module Numeric.Precision (Precision(..), solveExact, solveAdaptive) where

import FastPrelude
import qualified Numeric.LinearAlgebra as L
import Numeric.Stable

data Precision = Binary64 | Exact deriving (Eq,Show)

valid :: [[Rational]] -> [Rational] -> Bool
valid a b =
  let n = length b
      number x = denominator x > 0
  in n > 0 && length a == n && all number b &&
     all (\r -> length r == n && all number r) a

-- Eliminate a column before recurring. All arithmetic, including pivot
-- selection, uses the exact data. Zero denominators are never divided by.
eliminate :: [[Rational]] -> Maybe [Rational]
eliminate [] = Just []
eliminate rows =
  let pivot [] _ = Nothing
      pivot (r:rs) others =
        if head r == 0 then pivot rs (r:others)
        else let d = head r
                 lower v =
                   let t = head v/d
                   in zipWith (\x y -> x-t*y) (tail v) (tail r)
             in case eliminate (map lower (others ++ rs)) of
               Nothing -> Nothing
               Just xs -> Just (((last r - sum (zipWith (*) (tail r) xs))/d):xs)
  in pivot rows []

solveExact :: [[Rational]] -> [Rational] -> Maybe [Rational]
solveExact a b = if valid a b then eliminate (zipWith (\r y -> r ++ [y]) a b) else Nothing

-- For the index of the largest error, the reverse triangle inequality
-- gives ||A e||_inf >= min_i (|a_ii|-sum_{j/=i}|a_ij|) * ||e||_inf.
solveAdaptive :: [[Rational]] -> [Rational] -> Rational -> Maybe (Precision,[Rational])
solveAdaptive a b tol =
  let fallback _ = fmap (\x -> (Exact,x)) (solveExact a b)
      margin i r = 2*abs (r !! i)-sum (map abs r)
      assess xs =
        let x = map (\t -> if t == 0 then 0 else toRational t) xs
            residual r y = abs (sum (zipWith (*) r x)-y)
            worst = maximum (zipWith residual a b)
            bound = minimum (zipWith margin [0..length a-1] a)
        in if bound > 0 && worst <= tol*bound then Just (Binary64,x) else fallback ()
      approx r = fromRational r :: Double
  in if not (valid a b) || denominator tol <= 0 || tol < 0 then Nothing
     else if tol == 0 then fallback ()
     else case L.fromRows (map (map approx) a) of
       Nothing -> Nothing
       Just m -> case L.solve m (map approx b) of
         Nothing -> fallback ()
         Just xs -> assess xs
