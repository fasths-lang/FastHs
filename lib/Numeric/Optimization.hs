module Numeric.Optimization (minimize, maximize, gradientDescent) where

import FastPrelude
import Numeric.Stable

-- Golden-section search. Requires a finite unimodal objective on the
-- closed interval. Return (argument, value), including endpoint minima.
minimize :: (Double -> Double) -> Double -> Double -> Double -> Int -> Maybe (Double,Double)
minimize f lo hi tol iterations =
  let ratio = 0.6180339887498948482
      best a b = if snd a <= snd b then a else b
      left a b = b-ratio*(b-a)
      right a b = a+ratio*(b-a)
      go a b x y u v k =
        if not (finite u && finite v) then Nothing
        else if b-a <= tol then
          let l = f lo
              h = f hi
          in if finite l && finite h then Just (best (best (lo,l) (hi,h)) (best (x,u) (y,v)))
             else Nothing
        else if k == 0 || x >= y then Nothing
        else if u <= v then let t = left a y in go a y t x (f t) u (k-1)
        else let t = right x b in go x b y t v (f t) (k-1)
  in if iterations < 0 || tol <= 0 || lo > hi || not (all finite [lo,hi,hi-lo,tol]) then Nothing
     else let x = left lo hi
              y = right lo hi
          in go lo hi x y (f x) (f y) iterations

maximize :: (Double -> Double) -> Double -> Double -> Double -> Int -> Maybe (Double,Double)
maximize f lo hi tol steps =
  fmap (\(x,y) -> (x,negate y)) (minimize (\x -> negate (f x)) lo hi tol steps)

-- Fixed learning rate. Convergence is measured by the L2 gradient norm.
gradientDescent :: ([Double] -> [Double]) -> [Double] -> Double -> Double -> Int -> Maybe [Double]
gradientDescent gradient initial step tol steps =
  let n = length initial
      go x k =
        if not (all finite x) then Nothing
        else let g = gradient x
             in if length g /= n || not (all finite g) then Nothing
                else if norm2 g <= tol then Just x
                else if k == 0 then Nothing
                else go (zipWith (\p d -> p-step*d) x g) (k-1)
  in if n == 0 || step <= 0 || tol <= 0 || steps < 0 || not (finite step && finite tol)
     then Nothing else go initial steps
