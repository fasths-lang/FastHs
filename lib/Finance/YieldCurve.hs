-- Single discount curve. Dates have already been converted to year
-- fractions by the caller. The settlement discount is exactly one.
module Finance.YieldCurve
  ( Curve, Instrument(..), fromDiscounts, fromZeroRates, bootstrap, bootstrapPar
  , discount, zeroRate, forwardRate, presentValue, parSwapRate ) where

import FastPrelude
import Numeric.Stable
import qualified Data.Vector as V

-- Deposits and forwards use simple rates and explicit accrual. Swap
-- coupons are (time, accrual), cash bonds are (time, cash), dirty price.
data Instrument = Deposit Double Double Double
                | Forward Double Double Double Double
                | Swap [(Double,Double)] Double
                | CashBond [(Double,Double)] Double

data Curve = Curve (V.Vector (Double,Double,Double))

validSeries :: [(Double,Double)] -> Bool
validSeries xs =
  let go t [] = True
      go t ((u,y):ys) = u > t && finite u && finite y && go u ys
  in not (null xs) && go 0 xs

fromDiscounts :: [(Double,Double)] -> Maybe Curve
fromDiscounts xs =
  if validSeries xs && all (\(_,d) -> d > 0) xs
  then Just (Curve (V.fromList ((0,1,0):map (\(t,d) -> (t,d,log d)) xs)))
  else Nothing

fromZeroRates :: [(Double,Double)] -> Maybe Curve
fromZeroRates xs = fromDiscounts (map (\(t,r) -> (t,exp (negate r*t))) xs)

-- Binary search and log-linear interpolation. No extrapolation.
discount :: Curve -> Double -> Maybe Double
discount (Curve v) t =
  let lastIndex = V.length v-1
      (end,_,_) = v V.! lastIndex
      seek i j =
        if j-i <= 1 then
          let (l,a,x) = v V.! i
              (r,b,y) = v V.! j
              s = (t-l)/(r-l)
          in if t == l then a else if t == r then b else exp (x+s*(y-x))
        else let mid = i+quot (j-i) 2
                 (k,_,_) = v V.! mid
             in if t < k then seek i mid else seek mid j
  in if not (finite t) || t < 0 || t > end then Nothing
     else let d = seek 0 lastIndex in if d > 0 && finite d then Just d else Nothing

zeroRate :: Curve -> Double -> Maybe Double
zeroRate c t = if t <= 0 then Nothing else case discount c t of
  Just d -> checked (negate (log d)/t)
  Nothing -> Nothing

forwardRate :: Curve -> Double -> Double -> Double -> Maybe Double
forwardRate c start end accrual =
  if start >= end || accrual <= 0 || not (finite accrual) then Nothing
  else case (discount c start, discount c end) of
    (Just a,Just b) -> checked ((a-b)/b/accrual)
    _ -> Nothing

presentValue :: Curve -> [(Double,Double)] -> Maybe Double
presentValue c flows =
  let go [] xs = checked (compensatedSum xs)
      go ((t,x):rest) xs = case discount c t of
        Nothing -> Nothing
        Just d -> go rest ((x*d):xs)
  in go flows []

parSwapRate :: Curve -> [(Double,Double)] -> Maybe Double
parSwapRate c coupons =
  if not (validSeries coupons && all (\(_,a) -> a > 0) coupons) then Nothing
  else case (discount c (fst (last coupons)), presentValue c coupons) of
    (Just d,Just annuity) -> if annuity > 0 then checked ((1-d)/annuity) else Nothing
    _ -> Nothing

-- O(n) fast path for consecutive spot-start par swaps with a shared
-- coupon grid. Each time increment is also that period's accrual.
bootstrapPar :: [(Double,Double)] -> Maybe Curve
bootstrapPar quotes =
  let go t ann [] ds = fromDiscounts (reverse ds)
      go t ann ((u,r):rest) ds =
        let h = u-t
            scale = 1+r*h
            d = (1-r*ann)/scale
        in if scale <= 0 || d <= 0 || not (finite d) then Nothing
           else go u (ann+h*d) rest ((u,d):ds)
  in if validSeries quotes then go 0 0 quotes [] else Nothing

-- Split known coupons from cash flows inside the new segment. Solve
-- the last node directly if there are no intervening payments. Otherwise
-- use monotonicity of positive payments in the terminal log discount.
fit :: Curve -> Double -> Double -> [(Double,Double)] -> Double -> Maybe (Double,Double)
fit _ _ _ [] _ = Nothing
fit c prev base flows price =
  let (end,amount) = last flows
      (known,new) = span (\(t,_) -> t <= prev) (init flows)
      logBase = log base
      pv z =
        let term (t,x) = x*exp (logBase+((t-prev)/(end-prev))*(z-logBase))
        in foldl (\v f -> v+term f) (amount*exp z) new
      root target l r k =
        let mid = (l+r)*0.5
        in if k == 0 || mid == l || mid == r then exp mid
           else if pv mid < target then root target mid r (k-1) else root target l mid (k-1)
  in if not (validSeries flows && finite price) || end <= prev || amount <= 0 then Nothing
     else case presentValue c known of
       Nothing -> Nothing
       Just value ->
         let target = price-value
         in if target <= 0 || not (finite target) then Nothing
            else if null new then Just (end,target/amount)
            else if any (\(_,x) -> x < 0) new || pv (-700) > target || pv 700 < target then Nothing
            else let d = root target (-700) 700 80
                 in if abs (pv (log d)-target) <= 1.0e-11*target then Just (end,d) else Nothing

node :: Curve -> Double -> Double -> Instrument -> Maybe (Double,Double)
node c prev base (Deposit t alpha rate) = node c prev base (Forward 0 t alpha rate)
node c prev base (Forward start t alpha rate) =
  if start > prev || t <= prev || alpha <= 0 || not (all finite [alpha,rate,t]) then Nothing
  else case discount c start of
    Nothing -> Nothing
    Just d -> Just (t,d/(1+alpha*rate))
node c prev base (Swap schedule rate) =
  if not (validSeries schedule && finite rate && all (\(_,h) -> h > 0) schedule) then Nothing
  else let (end,_) = last schedule
           pay (t,h) = (t,rate*h+(if t == end then 1 else 0))
       in fit c prev base (map pay schedule) 1
node c prev base (CashBond flows price) = fit c prev base flows price

bootstrap :: [Instrument] -> Maybe Curve
bootstrap instruments =
  let go points [] = fromDiscounts (reverse points)
      go points (x:xs) =
        let (t,d) = case points of
                      [] -> (0,1)
                      (p:_) -> p
            c = Curve (V.fromList (reverse (map (\(u,y) -> (u,y,log y)) points ++ [(0,1,0)])))
        in case node c t d x of
          Nothing -> Nothing
          Just (end,z) -> if z <= 0 || not (finite z) then Nothing else go ((end,z):points) xs
  in go [] instruments
