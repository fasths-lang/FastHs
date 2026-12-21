-- Scalar numerical methods with explicit stopping criteria and failure.
module Numeric.Analysis
  ( bisect, newton, derivative, simpson, integrateRK4, interpolate, polynomial ) where

import FastPrelude
import Numeric.Stable

-- Absolute tolerance on the abscissa. The caller supplies a continuous
-- function and a sign-changing bracket. Never multiply two residuals.
bisect :: (Double -> Double) -> Double -> Double -> Double -> Int -> Maybe Double
bisect f lo hi tol steps =
  -- Only called for finite, nonzero values. Inspect the two sign bits
  -- directly, including for tiny values whose product would underflow.
  let sameSign u v = xorI (f64ToBits u) (f64ToBits v) >= 0
      go a b fa left =
        let mid = 0.5*a + 0.5*b
        in if b-a <= tol then Just mid
           else if left == 0 || mid == a || mid == b then Nothing
           else let v = f mid
                in if not (finite v) then Nothing
                   else if v == 0 then Just mid
                   else if sameSign v fa then go mid b v (left-1)
                   else go a mid fa (left-1)
  in if steps < 0 || tol <= 0 || lo > hi || not (all finite [lo,hi,tol]) then Nothing
     else let x = f lo
              y = f hi
          in if not (finite x && finite y) then Nothing
             else if x == 0 then Just lo else if y == 0 then Just hi
             else if sameSign x y then Nothing else go lo hi x steps

-- Absolute residual tolerance. A zero derivative fails away from a root.
newton :: (Double -> Double) -> (Double -> Double) -> Double -> Double -> Int -> Maybe Double
newton f df start tol steps =
  let go x k =
        if not (finite x) then Nothing
        else let y = f x
             in if not (finite y) then Nothing
                else if abs y <= tol then Just x
                else if k <= 0 then Nothing
                else let d = df x
                     in if d == 0 || not (finite d) then Nothing
                        else go (x-y/d) (k-1)
  in if not (finite tol) || tol <= 0 || steps < 0 then Nothing else go start steps

derivative :: (Double -> Double) -> Double -> Double -> Maybe Double
derivative f x h =
  let a = x-h
      b = x+h
  in if h <= 0 || a == x || b == x || not (all finite [a,b,b-a]) then Nothing
     else checked ((f b - f a) / (b-a))

simpson :: (Double -> Double) -> Double -> Double -> Int -> Maybe Double
simpson f a b n =
  if n <= 0 || odd n || not (all finite [a,b,b-a]) then Nothing
  else let h = (b-a) / fromIntegral n
           go i z = if i == n then checked ((z+f b)*(h/3.0))
                    else let w = if odd i then 4.0 else 2.0
                         in go (i+1) (z + w*f (a+fromIntegral i*h))
       in go 1 (f a)

-- Classical fixed-step Runge-Kutta for y' = f(t,y).
integrateRK4 :: (Double -> Double -> Double) -> Double -> Double -> Double -> Int -> Maybe Double
integrateRK4 f a b initial n =
  if n <= 0 || not (all finite [a,b,b-a,initial]) then Nothing
  else let h = (b-a) / fromIntegral n
           go i y =
             if not (finite y) then Nothing
             else if i == n then Just y
             else let t = a+fromIntegral i*h
                      u = f t y
                      v = f (t+h/2) (y+h*u/2)
                      w = f (t+h/2) (y+h*v/2)
                      z = f (t+h) (y+h*w)
                  in go (i+1) (y+h/6*(u+2*v+2*w+z))
       in go 0 initial

-- Validate the entire table. Do not extrapolate beyond the end knots.
interpolate :: [(Double,Double)] -> Double -> Maybe Double
interpolate points x =
  let valid a [] = True
      valid a ((b,y):rest) = a < b && finite (b-a) && finite y && valid b rest
      go a y [] = if x == a then Just y else Nothing
      go a y ((b,z):rest) =
        if x > b then go b z rest
        else let t = (x-a)/(b-a) in checked ((1-t)*y+t*z)
  in case points of
       [] -> Nothing
       ((a,y):ps) -> if finite x && x >= a && finite a && finite y && valid a ps
                     then go a y ps else Nothing

-- Highest coefficient first.
polynomial :: [Double] -> Double -> Double
polynomial cs x = foldl (\a c -> a*x+c) 0.0 cs
