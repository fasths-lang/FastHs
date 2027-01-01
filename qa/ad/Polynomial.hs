module Polynomial where

f :: Double -> Double -> Double
f x y = x*x*y+x

square :: Double -> Double
square a = a*a - 2.0

shared :: Double -> Double -> Double
shared x y = let v = square x + y in v*v + x
