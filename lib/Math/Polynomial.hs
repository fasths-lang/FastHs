-- Descending powers, consistent with Numeric.Analysis.polynomial.
module Math.Polynomial (evaluate, differentiate, integrate, multiply, realRoots) where

import FastPrelude
import Numeric.Stable
import Numeric.Analysis (polynomial)
import Numeric.Signal (convolve)

evaluate :: [Double] -> Double -> Double
evaluate = polynomial

differentiate :: [Double] -> [Double]
differentiate xs =
  let go _ [] acc = reverse acc
      go _ [_] acc = reverse acc
      go n (x:rest) acc = go (n-1) rest ((fromIntegral n*x):acc)
  in go (length xs-1) xs []

integrate :: [Double] -> Double -> [Double]
integrate xs constant =
  let go _ [] acc = reverse (constant:acc)
      go n (x:rest) acc = go (n-1) rest ((x/fromIntegral n):acc)
  in go (length xs) xs []

multiply :: [Double] -> [Double] -> [Double]
multiply = convolve

-- Distinct real roots of a*x^2 + b*x + c, in ascending order.
-- Nothing denotes indeterminacy or an unrepresentable calculation.
realRoots :: Double -> Double -> Double -> Maybe [Double]
realRoots a b c
  | not (all finite [a,b,c]) = Nothing
  | a == 0 && b == 0 = if c == 0 then Nothing else Just []
  | a == 0 = fmap (\x -> [x]) (checked (negate c/b))
  | otherwise =
      let s = max (abs a) (max (abs b) (abs c))
          x = a/s
          y = b/s
          z = c/s
          disc = y*y-4*x*z
      in if x == 0 || (z == 0 && c /= 0) || (y == 0 && b /= 0) then Nothing
         else if disc < 0 then Just []
         else if disc == 0 then fmap (\root -> [root]) (checked (negate y/(2*x)))
         else let q = (-0.5)*(y + (if y < 0 then negate (sqrt disc) else sqrt disc))
                  r = q/x
                  t = z/q
              in if finite r && finite t then Just [min r t,max r t] else Nothing
