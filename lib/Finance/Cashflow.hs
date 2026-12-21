-- Effective rates per period. The first equally spaced amount is at t=0.
module Finance.Cashflow
  ( presentValue, futureValue, payment, npv, irr, xnpv, xirr ) where

import FastPrelude
import Data.Time.Calendar (Date)
import Finance.Calendar (Basis, yearFraction)
import Numeric.Analysis (bisect)
import Numeric.Stable

futureValue :: Double -> Double -> Double -> Maybe Double
futureValue rate time amount =
  if rate <= -1 || not (all finite [rate,time,amount]) then Nothing
  else if amount == 0 then Just 0 else checked (amount * exp (time*log1p rate))

presentValue :: Double -> Double -> Double -> Maybe Double
presentValue rate time amount = futureValue rate (negate time) amount

-- Positive payment for a positive principal, paid at period ends.
payment :: Double -> Int -> Double -> Maybe Double
payment rate n principal =
  if rate <= -1 || n <= 0 || not (finite rate && finite principal) then Nothing
  else if rate == 0 then Just (principal/fromIntegral n)
  else checked (principal*rate / negate (expm1 (negate (fromIntegral n) * log1p rate)))

npv :: Double -> [Double] -> Maybe Double
npv r xs =
  if null xs || r <= -1 || not (finite r && all finite xs) then Nothing
  else checked (foldl (\v x -> x+v/(1+r)) 0.0 (reverse xs))

-- A bracket chooses a root. Multiple sign changes can give multiple IRRs.
root :: (Double -> Maybe Double) -> Double -> Double -> Maybe Double
root value lo hi =
  if lo <= -1 || hi <= lo then Nothing
  else let f r = case value r of
                   Just x -> x
                   Nothing -> 0.0/0.0
       in bisect f lo hi 1.0e-12 128

irr :: [Double] -> Double -> Double -> Maybe Double
irr xs lo hi =
  if any (<0) xs && any (>0) xs
  then let rev = reverse xs
       in root (\r -> checked (foldl (\v x -> x+v/(1+r)) 0.0 rev)) lo hi
  else Nothing

times :: Basis -> [(Date,Double)] -> Maybe [(Double,Double)]
times _ [] = Nothing
times basis flows@((start,_):_) =
  let go [] acc = Just (reverse acc)
      go ((date,x):rest) acc =
        if date < start || not (finite x) then Nothing
        else case yearFraction basis start date of
          Nothing -> Nothing
          Just t -> go rest ((t,x):acc)
  in go flows []

discount :: [(Double,Double)] -> Double -> Maybe Double
discount flows r =
  if r <= -1 || not (finite r) then Nothing
  else let k = negate (log1p r)
           pv (t,x) = if x == 0 then 0 else x*exp (k*t)
       in checked (compensatedSum (map pv flows))

xnpv :: Basis -> Double -> [(Date,Double)] -> Maybe Double
xnpv basis r flows = case times basis flows of
  Nothing -> Nothing
  Just xs -> discount xs r

xirr :: Basis -> [(Date,Double)] -> Double -> Double -> Maybe Double
xirr basis flows lo hi = case times basis flows of
  Just xs | any (\(_,x) -> x < 0) xs && any (\(_,x) -> x > 0) xs && any (\(t,_) -> t > 0) xs ->
    root (discount xs) lo hi
  _ -> Nothing
