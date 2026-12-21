-- European options with constant continuously compounded rates and
-- dividend yield. Vega and rho are per unit, theta per elapsed year.
module Finance.Options
  ( Side(..), Market, market, premium, Greeks(..), greeks, impliedVolatility ) where

import FastPrelude
import Numeric.Stable
import Numeric.Distribution (normalCDF, normalPDF)
import Numeric.Analysis (bisect)

data Side = Call | Put deriving (Eq,Show)
data Market = Market Double Double Double Double Double
data Greeks = Greeks Double Double Double Double Double deriving (Eq,Show)

-- Spot, strike, time in years, interest rate, dividend yield.
market :: Double -> Double -> Double -> Double -> Double -> Maybe Market
market s k t r q =
  if s <= 0 || k <= 0 || t < 0 || not (finite s && finite k && finite t && finite r && finite q) then Nothing
  else let a = s*exp (negate q*t)
           b = k*exp (negate r*t)
       in if a > 0 && b > 0 && finite a && finite b then Just (Market a b t r q) else Nothing

-- Use log differences for extreme ratios and log1p near the money.
scores :: Double -> Double -> Double -> (Double,Double)
scores a b v =
  let m = if abs (a-b) < 0.5*b then log1p ((a-b)/b) else log a-log b
      z = m/v
  in (z+v/2,z-v/2)

premium :: Side -> Market -> Double -> Maybe Double
premium side (Market a b t _ _) vol =
  if vol < 0 || not (finite vol) then Nothing
  else let sign = if side == Call then 1.0 else -1.0
           v = vol*sqrt t
           intrinsic = max 0.0 (sign*(a-b))
       in if v == 0 then Just intrinsic
          else if not (finite v) then Nothing
          else let (u,w) = scores a b v
                   value = sign*(a*normalCDF (sign*u) - b*normalCDF (sign*w))
               in if finite value then Just (max intrinsic value) else Nothing

-- Delta, gamma, vega, theta and rho, in that order.
greeks :: Side -> Market -> Double -> Maybe Greeks
greeks side (Market a b t r q) vol =
  let v = vol*sqrt t
  in if v <= 0 || not (finite v) then Nothing
     else let (u,w) = scores a b v
              d = exp (negate q*t)
              s = a/d
              sign = if side == Call then 1.0 else -1.0
              p = sign*normalCDF (sign*u)
              z = sign*normalCDF (sign*w)
              pdf = normalPDF u
              delta = d*p
              gamma = d*pdf/(s*v)
              vega = a*pdf*sqrt t
              theta = q*a*p-r*b*z-a*pdf*vol/(2*sqrt t)
              rho = b*t*z
          in if all finite [delta,gamma,vega,theta,rho] then Just (Greeks delta gamma vega theta rho)
             else Nothing

-- The final argument is the caller's maximum admissible volatility.
impliedVolatility :: Side -> Market -> Double -> Double -> Maybe Double
impliedVolatility side m@(Market a b t _ _) target cap =
  let upper = if side == Call then a else b
      f vol = case premium side m vol of
                Just x -> x-target
                Nothing -> 0.0/0.0
  in if t <= 0 || target < 0 || target >= upper || cap <= 0 || not (finite target)
     then Nothing else bisect f 0 cap 1.0e-12 128
