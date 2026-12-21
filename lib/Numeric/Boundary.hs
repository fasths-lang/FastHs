-- One-dimensional finite differences on a uniform interior grid.
module Numeric.Boundary (tridiagonal, poisson, heatStep) where
import FastPrelude
import Numeric.Stable (finite)

-- Thomas elimination without pivoting. The off-diagonals have n-1
-- elements. Return Nothing at a zero pivot, including invertible cases.
tridiagonal :: [Double] -> [Double] -> [Double] -> [Double] -> Maybe [Double]
tridiagonal lower main upper rhs =
  let n = length main
      back [] _ xs = Just xs
      back ((c,d):ps) x xs =
        let v = d-c*x in if finite v then back ps v (v:xs) else Nothing
      go (a:as) (b:bs) (c:cs) (d:ds) u v acc =
        let p = b-a*u
            k = c/p
            r = (d-a*v)/p
        in if p == 0 || not (finite p && finite k && finite r) then Nothing
           else go as bs cs ds k r ((k,r):acc)
      go _ _ _ _ _ _ acc = back acc 0 []
  in if n == 0 || length rhs /= n || length lower /= n-1 || length upper /= n-1
     then Nothing else go (0:lower) main (upper ++ [0]) rhs 0 0 []

-- Apply boundary weights to the first and last interior equation. For a
-- single interior node both weights contribute to the same equation.
boundary :: Double -> Double -> [Double] -> [Double]
boundary l r xs =
  let bump d (y:ys) = (y+d):ys
      bump _ [] = []
  in reverse (bump r (reverse (bump l xs)))

-- -u'' = f on [0,1], Dirichlet values, returns endpoints too.
poisson :: (Double -> Double) -> Int -> Double -> Double -> Maybe [Double]
poisson f n l r
  | n < 1 || n == maxBound = Nothing
  | otherwise =
  let h = 1/fromIntegral (n+1)
      side = replicate (n-1) (-1)
      rhs = boundary l r (map (\i -> h*h*f (h*fromIntegral i)) [1..n])
  in fmap (\xs -> l:xs ++ [r]) (tridiagonal side (replicate n 2) side rhs)

-- Implicit Euler for u_t = diffusivity*u_xx. Dirichlet endpoints fixed.
heatStep :: Double -> Double -> Double -> [Double] -> Maybe [Double]
heatStep diffusivity dt dx grid
  | length grid < 3 || dt < 0 || diffusivity < 0 || dx <= 0 = Nothing
  | otherwise =
  let n = length grid-2
      t = (diffusivity/dx)*(dt/dx)
      side = replicate (n-1) (-t)
      l = head grid
      r = last grid
      rhs = boundary (t*l) (t*r) (tail (init grid))
  in if not (all finite [diffusivity,dt,dx,t]) then Nothing
     else fmap (\xs -> l:xs ++ [r]) (tridiagonal side (replicate n (1+2*t)) side rhs)
