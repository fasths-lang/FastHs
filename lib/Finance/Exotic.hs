-- Constant continuous rates and dividends. European geometric-average
-- prices use a continuous fixing window from now to maturity. Tree
-- barriers are observed at time zero and every time step, with no rebate.
module Finance.Exotic
  ( Contract, contract, digital, geometricAsian, AsianSlice, prepareAsian, asianAt, Exercise(..), tree ) where

import FastPrelude
import Finance.Options (Side(..))
import Numeric.Distribution (normalCDF)
import Numeric.Stable
import qualified Data.Vector as V

data Contract = Contract Double Double Double Double Double Double

data Exercise = European | American | DownOut Double | UpOut Double | DownIn Double | UpIn Double

contract :: Double -> Double -> Double -> Double -> Double -> Double -> Maybe Contract
contract spot strike years rate dividend vol =
  if spot <= 0 || strike <= 0 || years < 0 || vol < 0 ||
     not (finite spot && finite strike && finite years && finite rate && finite dividend && finite vol)
  then Nothing else Just (Contract spot strike years rate dividend vol)

-- One unit of cash, strict inequality at maturity.
digital :: Side -> Contract -> Maybe Double
digital side (Contract s k t r q vol) =
  let v = vol*sqrt t
      sign = if side == Call then 1 else -1
      m = (if abs (s-k) < 0.5*k then log1p ((s-k)/k) else log s-log k)+(r-q)*t
      prob = if v == 0 then (if sign*m > 0 then 1 else 0)
             else normalCDF (sign*(m/v-v/2))
  in if not (finite v && finite m) then Nothing else checked (exp (negate r*t)*prob)

-- A common fixing window and model shared by a strip of strikes.
data AsianSlice = AsianSlice Double Double Double

prepareAsian :: Contract -> Maybe AsianSlice
prepareAsian (Contract s _ t r q vol) =
  let d = exp (negate r*t)
      f = s*exp (((r-q)*0.5-vol*vol/12)*t)
      v = vol*sqrt (t/3)
  in if t == 0 then Just (AsianSlice s 1 0)
     else if d > 0 && f > 0 && finite d && finite f && finite v then Just (AsianSlice f d v)
     else Nothing

-- Near the strike, evaluate log(F/K) as 2*atanh((F-K)/(F+K)).
-- For |z|<=1/8, the omitted terms sum to less than 8e-19.
logMoneyness :: Double -> Double -> Double
logMoneyness f k =
  let z = (f-k)/(f+k)
      x = z*z
      y = x*x
      p = 1+x*(1.0/3)+y*(1/5+x*(1.0/7))
      q = 1/9+x*(1.0/11)+y*(1/13+x*(1.0/15))
      w = 1/17+x*(1.0/19)
  in if abs z <= 0.125 && finite (f+k) then 2*z*(p+y*y*(q+y*y*w)) else log f-log k

asianAt :: Side -> AsianSlice -> Double -> Maybe Double
asianAt side (AsianSlice f d v) k =
  let sign = if side == Call then 1.0 else -1.0
      intrinsic = max 0 (sign*(f-k))
  in if not (finite k) || k <= 0 then Nothing
     else if v == 0 then checked (d*intrinsic)
     else let z = logMoneyness f k/v
              u = sign*(z+0.5*v)
              w = sign*(z-0.5*v)
              price = sign*(f*normalCDF u-k*normalCDF w)
          in if finite price then checked (d*max intrinsic price) else Nothing

geometricAsian :: Side -> Contract -> Maybe Double
geometricAsian side m@(Contract _ k _ _ _ _) = case prepareAsian m of
  Just slice -> asianAt side slice k
  Nothing -> Nothing

barrier :: Exercise -> Double
barrier (DownIn x) = x
barrier (UpIn x) = x
barrier (DownOut x) = x
barrier (UpOut x) = x
barrier _ = 1

knocked :: Exercise -> Double -> Bool
knocked (DownOut h) x = x <= h
knocked (UpOut h) x = x >= h
knocked _ _ = False

early :: Exercise -> Bool
early American = True
early _ = False

-- At a node with j up moves on layer i, use S[n+2*j-i]. The
-- previous layer can overwrite its left child in ascending j order.
rollback :: Exercise -> Side -> Contract -> Int -> Maybe Double
rollback style side (Contract s k t r q vol) n =
  let h = t/fromIntegral n
      a = vol*sqrt h
      drift = (r-q)*h
      p = if a == 0 then 0.5 else expm1 (drift+a)/expm1 (2*a)
      discount = exp (negate r*h)
      up = discount*p
      down = discount*(1-p)
      sign = if side == Call then 1 else -1
      exercise spot = max 0 (sign*(spot-k))
      levels = V.generate (2*n+1) (\i -> s*exp (fromIntegral (i-n)*a))
      price i j = if a == 0 then s*exp (fromIntegral i*drift) else levels V.! (n+2*j-i)
      go i j b =
        if i < 0 then checked (primPackedAt b 0)
        else if j > i then go (i-1) 0 b
        else let x = price i j
                 next = if i == n then exercise x
                        else down*primPackedAt b j+up*primPackedAt b (j+1)
                 v = if knocked style x then 0 else if early style then max (exercise x) next else next
             in if x <= 0 || not (finite x && finite v && finite next) then Nothing
                else go i (j+1) (primListPoke b j v)
  in if p < 0 || p > 1 || not (all finite [a,p,discount,drift]) || discount <= 0 then Nothing
     else go n 0 (primListAlloc (n+1))

tree :: Exercise -> Side -> Contract -> Int -> Maybe Double
tree style side m n =
  let knockIn out =
        case (rollback European side m n,rollback out side m n) of
          (Just vanilla,Just z) -> checked (max 0 (vanilla-z))
          _ -> Nothing
  in if n < 1 || n >= quot (quot maxBound 8) 2 || barrier style <= 0 || not (finite (barrier style)) then Nothing
     else case style of
       DownIn x -> knockIn (DownOut x)
       UpIn x -> knockIn (UpOut x)
       _ -> rollback style side m n
