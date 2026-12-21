module Main where

import Numeric.AutoDiff
import Numeric.Quadrature
import Numeric.Stable

close :: Double -> Double -> Bool
close x y = abs (x-y) < 1.0e-11

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "calculus test"

main :: IO ()
main = withRegion 16777216 $ do
  let (v,d) = valueAndDerivative (\x -> exp (sin x) + x*x/(x+1)) 0
  check (v == 1 && d == 1 && close (diff (\x -> sqrt x-log x) 4) 0)
  check (directional (\xs -> product xs + constant 1) [2,3] [4,5] == Just (7,22) &&
         directional sum [1] [] == Nothing && isNaN (diff abs 0) && isNaN (diff signum 0))
  let trig x = sin (asin x) + cos (acos x) + tan (atan x)
      hyper x = sinh (asinh x) + cosh (acosh (x+1)) + tanh (atanh x)
  check (close (diff trig 0.3) 3 && close (diff hyper 0.3) 3 &&
         close (diff (\x -> negate (x*0.5)+pi) 5) (-0.5))
  check (close (gauss8 (\x -> x^14) 1 (-1)) (-2/15))
  check (case estimate (\x -> 1/(1+x*x)) (-1) 1 1.0e-11 128 of
           Just (z,e,n) -> close z (pi/2) && e <= 1.0e-11 && n > 1
           Nothing -> False)
  check (integrate sin 1 1 1.0e-9 1 == Just 0 &&
         integrate exp 0 1 1.0e-18 1 == Nothing &&
         integrate (\_ -> 0/0) 0 1 0.1 5 == Nothing &&
         integrate sin 0 1 0 1 == Nothing &&
         (case integrate exp 2 0 1.0e-11 100 of
            Just z -> close z (1-exp 2)
            Nothing -> False))
  check (sumDerivatives (\x -> x*x) fromIntegral 5 == 20 &&
         sumDerivatives (\x -> x*x) fromIntegral 0 == 0)
  check (close (exp 709.5 / 1.3549863193146328e308) 1 && finite (exp 709.782712893384) &&
         isInfinite (exp 710) && exp (-746) == 0)
