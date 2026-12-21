module Numeric.Statistics
  ( Moments, empty, update, merge, moments, count, average, populationVariance
  , sampleVariance, mean, variance, stddev, covariance, correlation, linearFit
  , quantile, median, weightedMean ) where

import FastPrelude
import Data.List (sort)
import Numeric.Stable

-- Welford state. Invalid observations propagate to the checked queries.
data Moments = Moments Int Double Double

empty :: Moments
empty = Moments 0 0.0 0.0

count :: Moments -> Int
count (Moments n _ _) = n

update :: Moments -> Double -> Moments
update (Moments n m q) x =
  let delta = x-m
      u = m+delta/fromIntegral (n+1)
  in if n == maxBound then error "Moments count overflow"
     else Moments (n+1) u (q+delta*(x-u))

merge :: Moments -> Moments -> Moments
merge a@(Moments n u p) b@(Moments k v q)
  | n == 0 = b
  | k == 0 = a
  | k > maxBound-n = error "Moments count overflow"
  | otherwise =
      let w = fromIntegral k / fromIntegral (n+k)
          d = v-u
      in Moments (n+k) (u+d*w) (p+q+d*d*(fromIntegral n*w))

moments :: [Double] -> Moments
moments = foldl update empty

average :: Moments -> Maybe Double
average (Moments n m _) = if n == 0 then Nothing else checked m

populationVariance :: Moments -> Maybe Double
populationVariance (Moments n _ q) = if n < 1 then Nothing else checked (q/fromIntegral n)

sampleVariance :: Moments -> Maybe Double
sampleVariance (Moments n _ q) = if n < 2 then Nothing else checked (q/fromIntegral (n-1))

mean :: [Double] -> Maybe Double
mean = average . moments

variance :: [Double] -> Maybe Double
variance = sampleVariance . moments

stddev :: [Double] -> Maybe Double
stddev xs = case variance xs of
  Nothing -> Nothing
  Just v -> checked (sqrt v)

paired :: [Double] -> [Double] -> Maybe (Int,Double,Double,Double,Double,Double)
paired xs ys =
  let go [] [] n u v a b c = if n < 2 || not (all finite [u,v,a,b,c]) then Nothing
                              else Just (n,u,v,a,b,c)
      go (x:xx) (y:yy) n u v a b c =
        let m = fromIntegral (n+1) :: Double
            dx = x-u
            dy = y-v
            p = u+dx/m
            q = v+dy/m
        in go xx yy (n+1) p q (a+dx*(x-p)) (b+dy*(y-q)) (c+dx*(y-q))
      go _ _ _ _ _ _ _ _ = Nothing
  in go xs ys 0 0 0 0 0 0

covariance :: [Double] -> [Double] -> Maybe Double
covariance xs ys = case paired xs ys of
  Just (n,_,_,_,_,c) -> checked (c/fromIntegral (n-1))
  Nothing -> Nothing

correlation :: [Double] -> [Double] -> Maybe Double
correlation xs ys = case paired xs ys of
  Just (_,_,_,a,b,c) | a > 0 && b > 0 -> checked (c/sqrt a/sqrt b)
  _ -> Nothing

-- Ordinary least squares, returning (intercept,slope).
linearFit :: [Double] -> [Double] -> Maybe (Double,Double)
linearFit xs ys = case paired xs ys of
  Just (_,u,v,a,_,c) | a > 0 ->
    let slope = c/a
        intercept = v-slope*u
    in if finite slope && finite intercept then Just (intercept,slope) else Nothing
  _ -> Nothing

-- Linear interpolation at zero-based position p*(n-1), Hyndman-Fan type 7.
quantile :: Double -> [Double] -> Maybe Double
quantile p xs =
  if null xs || p < 0 || p > 1 || not (finite p && all finite xs) then Nothing
  else let ys = sort xs
           x = p*fromIntegral (length xs-1)
           i = floor x :: Int
           t = x-fromIntegral i
       in case drop i ys of
            (a:b:_) -> checked ((1-t)*a+t*b)
            [a] -> Just a
            _ -> Nothing

median :: [Double] -> Maybe Double
median = quantile 0.5

-- (value,non-negative weight) pairs. At least one weight must be positive.
weightedMean :: [(Double,Double)] -> Maybe Double
weightedMean xs =
  if not (all (\(x,w) -> finite x && finite w && w >= 0) xs) then Nothing
  else let den = compensatedSum (map snd xs)
       in if den > 0 && finite den then checked (compensatedSum (map (\(x,w) -> x*(w/den)) xs))
          else Nothing
