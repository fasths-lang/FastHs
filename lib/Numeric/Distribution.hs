module Numeric.Distribution
  ( normalPDF, normalCDF, normalSurvival, normalQuantile, exponentialCDF
  , poissonPMF, uniformOpen, normalPair ) where

import FastPrelude
import Crypto.Random (StdGen, nextInt)
import Numeric.Stable
import Numeric.Analysis (bisect)

normalPDF :: Double -> Double
normalPDF x = 0.39894228040143267794 * exp ((-0.5*x)*x)

-- Integral of exp(-t*t/2), through degree 35. The next alternating
-- term is below 2.2e-17 after scaling on [-1.5,1.5], before rounding.
center :: Double -> Double
center x =
  let z = -0.5*x*x
      z2 = z*z
      z4 = z2*z2
      z8 = z4*z4
      p0 = 1.00000000000000000e+00 + z*3.33333333333333315e-01
      p1 = 1.00000000000000006e-01 + z*2.38095238095238082e-02
      p2 = 4.62962962962962937e-03 + z*7.57575757575757575e-04
      p3 = 1.06837606837606838e-04 + z*1.32275132275132281e-05
      p4 = 1.45891690009337058e-06 + z*1.45038522231504685e-07
      p5 = 1.31225329638028042e-08 + z*1.08922210371485731e-09
      p6 = 8.35070279514723971e-11 + z*5.94779401363763460e-12
      p7 = 3.95542951645852569e-13 + z*2.46682701026445706e-14
      p8 = 1.44832646435981379e-15 + z*8.03273501241577328e-17
      lo = (p0+z2*p1)+z4*(p2+z2*p3)
      hi = (p4+z2*p5)+z4*(p6+z2*p7)
  in 0.5 + (0.39894228040143267794*x)*(lo+z8*(hi+z8*p8))

-- For larger positive arguments use the positive series or the
-- continued fraction for the Mills ratio to avoid subtracting from 1.
upper :: Double -> Double
upper x
  | x >= 40 = 0
  | x <= 1.5 = center (negate x)
  | x < 3 =
      let go k term acc =
            let next = term*x*x / fromIntegral k
            in if k > 121 || acc+next == acc then acc else go (k+2) next (acc+next)
      in 0.5 - normalPDF x * go 3 x x
  | otherwise =
      let go k r = if k == 0 then r else go (k-1) (fromIntegral k/(x+r))
      in normalPDF x / (x+go 64 0)

normalCDF :: Double -> Double
normalCDF x = if abs x <= 1.5 then center x else if x < 0 then upper (negate x) else 1-upper x

normalSurvival :: Double -> Double
normalSurvival x = normalCDF (negate x)

normalQuantile :: Double -> Maybe Double
normalQuantile p =
  if not (p > 0 && p < 1) then Nothing
  else let t = min p (1-p)
       in case bisect (\x -> upper x - t) 0 40 1.0e-14 64 of
         Nothing -> Nothing
         Just z -> Just (if p < 0.5 then negate z else z)

exponentialCDF :: Double -> Double -> Maybe Double
exponentialCDF rate x =
  if rate <= 0 || not (finite rate && finite x) then Nothing
  else Just (if x <= 0 then 0 else negate (expm1 (negate rate*x)))

-- Work in log space, including for rates where exp(-rate) underflows.
poissonPMF :: Double -> Int -> Maybe Double
poissonPMF rate n =
  if n < 0 || rate < 0 || not (finite rate) then Nothing
  else if rate == 0 then Just (if n == 0 then 1 else 0)
  else let go i z = if i == 0 then checked (exp z)
                    else go (i-1) (z - log (fromIntegral i))
       in go n (fromIntegral n * log rate - rate)

-- Deterministic simulation using an explicit generator. Midpoints of
-- 2^52 equally sized intervals exclude both zero and one.
uniformOpen :: StdGen -> (Double,StdGen)
uniformOpen g =
  let (x,h) = nextInt g
  in ((fromIntegral (shrI x 12)+0.5)/4503599627370496.0,h)

normalPair :: StdGen -> ((Double,Double),StdGen)
normalPair g =
  let (u,g1) = uniformOpen g
      (v,g2) = uniformOpen g1
      r = sqrt (negate 2 * log u)
      a = 2*pi*v
  in ((r*cos a,r*sin a),g2)
