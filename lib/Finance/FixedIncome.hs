-- Fixed coupon bonds at a coupon boundary, with no accrued interest.
-- Face value and price use the same units. Both rates are nominal annual.
module Finance.FixedIncome
  ( Bond, bond, price, yieldToMaturity, macaulayDuration, modifiedDuration, convexity ) where

import FastPrelude
import Numeric.Stable
import Numeric.Analysis (bisect)

data Bond = Bond Double Double Int Int

-- face, annual coupon rate, coupons per year, remaining payment count
bond :: Double -> Double -> Int -> Int -> Maybe Bond
bond face rate frequency periods =
  if face <= 0 || rate < 0 || frequency <= 0 || periods <= 0 ||
     not (finite face && finite rate) then Nothing
  else let coupon = face * (rate / fromIntegral frequency)
       in if finite coupon then Just (Bond face coupon frequency periods) else Nothing

-- Discounted value, time-weighted value and second rate derivative.
terms :: Bond -> Double -> Maybe (Double,Double,Double)
terms (Bond face coupon frequency periods) y =
  let f = fromIntegral frequency :: Double
      q = 1+y/f
      go i discount p d c =
        let cash = if i == periods then face+coupon else coupon
            pv = cash*discount
            t = fromIntegral i / f
            price1 = p+pv
            time1 = d+t*pv
            curve1 = c+pv*(t/q)*((t+1/f)/q)
        in if i == periods then
             if price1 > 0 && all finite [price1,time1,curve1] then Just (price1,time1,curve1) else Nothing
           else go (i+1) (discount/q) price1 time1 curve1
  in if q <= 0 || not (finite q) then Nothing else go 1 (1/q) 0 0 0

price :: Bond -> Double -> Maybe Double
price b y = fmap (\(p,_,_) -> p) (terms b y)

macaulayDuration :: Bond -> Double -> Maybe Double
macaulayDuration b y = case terms b y of
  Just (p,d,_) -> checked (d/p)
  _ -> Nothing

modifiedDuration :: Bond -> Double -> Maybe Double
modifiedDuration b@(Bond _ _ f _) y = case macaulayDuration b y of
  Just d -> checked (d/(1+y/fromIntegral f))
  _ -> Nothing

convexity :: Bond -> Double -> Maybe Double
convexity b y = case terms b y of
  Just (p,_,c) -> checked (c/p)
  _ -> Nothing

yieldToMaturity :: Bond -> Double -> Double -> Double -> Maybe Double
yieldToMaturity b target lo hi =
  let f y = case price b y of
              Just p -> p-target
              Nothing -> 0.0/0.0
  in if target <= 0 || not (finite target) then Nothing else bisect f lo hi 1.0e-12 128
