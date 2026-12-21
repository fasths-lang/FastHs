-- One unit per year, paid continuously for five years. Differentiate
-- the discounted payment at each time, then integrate the derivative.
module Main where

import Numeric.AutoDiff
import Numeric.Quadrature

require :: Maybe Double -> Double
require Nothing = panic "quadrature failed"
require (Just x) = x

main :: IO ()
main = withRegion 1048576 $ do
  let years = 5.0
      rate = 0.04
      payment r t = exp (negate r*constant t)
      slope t = diff (\r -> payment r t) rate
      area f = require (integrate f 0 years 1.0e-11 255)
      present = area (\t -> exp (negate rate*t))
      sensitivity = area slope
      d = exp (negate rate*years)
      exact = (1-d)/rate
      derivative = ((1+years*rate)*d-1)/(rate*rate)
  if abs (present-exact) < 1.0e-11 && abs (sensitivity-derivative) < 1.0e-11
    then printDouble present >> printDouble sensitivity
    else panic "cash flow sensitivity check failed"
