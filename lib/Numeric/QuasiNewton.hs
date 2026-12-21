-- Unconstrained L-BFGS. Armijo backtracking rejects invalid trial points.
-- Retain at most 'memory' curvature pairs, newest first.
module Numeric.QuasiNewton (lbfgs, minimizeTape) where

import FastPrelude
import Numeric.Stable (finite,norm2)
import Numeric.Reverse (Tape,valueGradient)

type Pair = ([Double],[Double],Double)

dot :: [Double] -> [Double] -> Double
dot a b = sum (zipWith (*) a b)

axpy :: Double -> [Double] -> [Double] -> [Double]
axpy a x y = zipWith (\u v -> a*u+v) x y

direction :: [Pair] -> [Double] -> [Double]
direction history g =
  let gamma = case history of
        [] -> 1
        ((s,y,_):_) -> dot s y/dot y y
      down [] q acc = up acc (map (*gamma) q)
      down ((s,y,r):ps) q acc =
        let a = r*dot s q
        in down ps (axpy (negate a) y q) ((s,y,r,a):acc)
      up [] z = map negate z
      up ((s,y,r,a):ps) z = up ps (axpy (a-r*dot y z) s z)
      d = down history g []
  in if all finite d && dot g d < 0 then d else map negate g

lbfgs :: ([Double] -> Maybe (Double,[Double])) -> [Double] -> Double -> Int -> Int
      -> Maybe ([Double],Double)
lbfgs f initial tol limit memory =
  let n = length initial
      evaluate x =
        if not (all finite x) then Nothing
        else case f x of
          Just (v,g) | finite v && length g == n && all finite g -> Just (v,g)
          _ -> Nothing
      line x v d slope t k =
        if k == 0 then Nothing
        else let z = axpy t d x
             in case evaluate z of
               Just (w,h) | w < v && w <= v+1.0e-4*t*slope -> Just (z,w,h)
               _ -> line x v d slope (t/2) (k-1)
      go x v g history left =
        if norm2 g <= tol then Just (x,v)
        else if left == 0 then Nothing
        else let d = direction history g
             in case line x v d (dot d g) 1 64 of
               Nothing -> Nothing
               Just (z,w,h) ->
                 let s = zipWith (-) z x
                     y = zipWith (-) h g
                     p = dot s y
                     keep = finite p && p > 1.0e-12*norm2 s*norm2 y && finite (1/p)
                     -- Discard stale scaling when a step leaves positive curvature.
                     pairs = if keep then (s,y,1/p):take (memory-1) history else []
                 in go z w h pairs (left-1)
  in if n == 0 || memory < 1 || not (finite tol) || tol <= 0 || limit < 0 then Nothing
     else case evaluate initial of
       Nothing -> Nothing
       Just (v,g) -> go initial v g [] limit

minimizeTape :: Tape -> [Double] -> Double -> Int -> Int -> Maybe ([Double],Double)
minimizeTape t = lbfgs (valueGradient t)
