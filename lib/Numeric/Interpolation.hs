-- C1 shape-preserving or C2 natural cubic interpolation. Knots are
-- strictly increasing. Queries outside the knot interval return Nothing.
module Numeric.Interpolation (Curve, pchip, spline, evaluate, slope, bilinear) where

import FastPrelude
import qualified Data.Vector as V
import qualified Data.Matrix as M
import Numeric.Stable (finite,checked)
import Numeric.Boundary (tridiagonal)

data Curve = Curve (V.Vector Double) (V.Vector Double) (V.Vector Double)

ends :: Double -> Double -> Double -> Double -> Double
ends h g u v =
  let m = u+h/(h+g)*(u-v)
  in if u == 0 || signum m /= signum u then 0
     else if signum u /= signum v && abs m > 3*abs u then 3*u else m

harmonic :: Double -> Double -> Double -> Double -> Double
harmonic h g u v =
  if u == 0 || v == 0 || signum u /= signum v then 0
  else let t = (1+g/(h+g))/3
       in if abs u <= abs v then u/(t+(1-t)*(u/v)) else v/(t*(v/u)+(1-t))

build :: Bool -> [Double] -> [Double] -> Maybe Curve
build monotone xs ys
  | length xs < 2 || length xs /= length ys || not (all finite xs && all finite ys) = Nothing
  | otherwise =
  let n = length xs
      h = zipWith (-) (tail xs) xs
      d = zipWith (/) (zipWith (-) (tail ys) ys) h
      mid hs ds =
        let step (a,b) (u,v) = harmonic a b u v
        in zipWith step (zip hs (tail hs)) (zip ds (tail ds))
      endpoint (a:b:_) (u:v:_) = ends a b u v
      endpoint _ _ = 0
      assemble ms = if all finite ms then Just (Curve (V.fromList xs) (V.fromList ys) (V.fromList ms))
                    else Nothing
      natural _ =
        let sub = init (tail h)
            diag = zipWith (\x y -> 2*(x+y)) h (tail h)
            rhs = zipWith (\u v -> 6*(v-u)) d (tail d)
        in case tridiagonal sub diag sub rhs of
          Nothing -> Nothing
          Just zs ->
            let diff = zipWith3 (\u a (p,q) -> u-a*((2*p+q)/6)) d h (zip (0:zs) (zs ++ [0]))
                end = last d+last h*(last zs/6)
            in assemble (diff ++ [end])
  in if not (all (\v -> v > 0 && finite v) h && all finite d) then Nothing
     else if n == 2 then assemble [head d,head d]
     else if monotone then assemble (endpoint h d:mid h d ++ [endpoint (reverse h) (reverse d)])
     else natural ()

pchip :: [Double] -> [Double] -> Maybe Curve
pchip = build True
spline :: [Double] -> [Double] -> Maybe Curve
spline = build False

interpolate :: Bool -> Curve -> Double -> Maybe Double
interpolate derivative (Curve xs ys ms) x =
  let end = V.length xs-1
      search l r = if r-l == 1 then l
                   else let m = l+quot (r-l) 2 in if x < xs V.! m then search l m else search m r
      i = search 0 end
      j = i+1
      h = xs V.! j-xs V.! i
      t = (x-xs V.! i)/h
      s = 1-t
      a = ys V.! i
      b = ys V.! j
      u = ms V.! i
      v = ms V.! j
  in if not (finite x) || x < xs V.! 0 || x > xs V.! end then Nothing
     else if derivative then checked (6*s*t*((b-a)/h)+s*(1-3*t)*u+t*(3*t-2)*v)
     else checked (s*s*(1+2*t)*a+t*t*(1+2*s)*b+(h*s*t)*(s*u-t*v))

evaluate :: Curve -> Double -> Maybe Double
evaluate = interpolate False
slope :: Curve -> Double -> Maybe Double
slope = interpolate True

-- Coordinates (x,y) = (column,row), including the last row and column.
bilinear :: M.Matrix -> Double -> Double -> Maybe Double
bilinear a x y
  | not (finite x && finite y) || x < 0 || y < 0 ||
    x > fromIntegral (M.columns a-1) || y > fromIntegral (M.rows a-1) = Nothing
  | otherwise =
  let w = M.columns a-1
      h = M.rows a-1
      u = floor x
      v = floor y
      s = x-fromIntegral u
      t = y-fromIntegral v
      row i = (1-s)*M.at a i u+s*M.at a i (min w (u+1))
  in checked ((1-t)*row v+t*row (min h (v+1)))
