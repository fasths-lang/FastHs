module Numeric.Stable
  ( finite, checked, log1p, expm1, hypot, norm2, compensatedSum, logSumExp, logAddExp ) where

import FastPrelude

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)

checked :: Double -> Maybe Double
checked x = if finite x then Just x else Nothing

-- Recover the difference between x and the rounded increment in 1+x.
log1p :: Double -> Double
log1p x =
  let y = 1.0+x
  in if y == 1.0 then x
     else if y <= 0.0 || not (finite y) then log y
     else log y - ((y-1.0)-x)/y

expm1 :: Double -> Double
expm1 x =
  if abs x > 0.5 then exp x - 1.0
  else let go i a = if i <= 1 then x*a
                    else go (i-1) (1.0 + (x / fromIntegral i)*a)
       in go 18 1.0

hypot :: Double -> Double -> Double
hypot x y =
  if isInfinite x || isInfinite y then 1.0/0.0
  else if isNaN x || isNaN y then 0.0/0.0
  else let a = max (abs x) (abs y)
           b = min (abs x) (abs y)
       in if a == 0.0 then 0.0 else a * sqrt (1.0+(b/a)*(b/a))

norm2 :: [Double] -> Double
norm2 = foldl hypot 0.0

-- Neumaier summation retains the low part even if |x| exceeds |total|.
compensatedSum :: [Double] -> Double
compensatedSum xs =
  let step (s,c) x =
        let y = s+x
            err = if abs s >= abs x then (s-y)+x else (x-y)+s
        in (y, if finite y then c+err else 0.0)
      (total,lo) = foldl step (0.0,0.0) xs
  in total+lo

-- Extended-real log(exp(x)+exp(y)). Handle equal infinities before subtraction.
logAddExp :: Double -> Double -> Double
logAddExp x y =
  if isNaN x then x else if isNaN y then y
  else let m = max x y
       in if isInfinite m then m else m + log1p (exp (min x y - m))

logSumExp :: [Double] -> Maybe Double
logSumExp [] = Nothing
logSumExp xs =
  if not (all finite xs) then Nothing
  else let m = maximum xs
       in checked (m + log (compensatedSum (map (\x -> exp (x-m)) xs)))
