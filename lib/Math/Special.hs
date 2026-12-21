-- Real positive-domain gamma family and real error functions.
module Math.Special (logGamma, gamma, logBeta, beta, gammaP, gammaQ, erf, erfc, erfInv) where
import FastPrelude
import Numeric.Stable (finite,checked,log1p)
import Numeric.Distribution (normalSurvival,normalQuantile)

stirling :: Double -> Double
stirling y =
  let q = (1/y)/y
  in (1/12+q*(-1/360+q*(1/1260+q*(-1/1680+q*(1/1188-q*691/360360)))))/y

-- Shift the argument to >= 12 before applying Stirling's expansion.
logGamma :: Double -> Maybe Double
logGamma x =
  let go y offset =
        if y < 12 then go (y+1) (offset-log y)
        else checked (((y-0.5)*log y-y)+0.91893853320467274178+stirling y+offset)
  in if not (finite x) || x <= 0 then Nothing
     else if x == 1 || x == 2 then Just 0 else go x 0

gamma :: Double -> Maybe Double
gamma x = logGamma x >>= (\l -> checked (exp l))

logBeta :: Double -> Double -> Maybe Double
logBeta a b =
  let x = min a b
      y = max a b
      s = x+y
  in if not (all finite [a,b,s]) || x <= 0 then Nothing
     else if y < 12 then do
       u <- logGamma x
       v <- logGamma y
       w <- logGamma s
       checked (u+v-w)
     else if x < 12 then do
       u <- logGamma x
       -- logGamma(y) and logGamma(y+x) can round to the same value.
       checked (u-x*log y+(x-(s-0.5)*log1p (x/y))+stirling y-stirling s)
     else checked (0.91893853320467274178+0.5*(log s-log x-log y)-
                   x*log1p (y/x)-y*log1p (x/y)+stirling x+stirling y-stirling s)

beta :: Double -> Double -> Maybe Double
beta a b = logBeta a b >>= (\l -> checked (exp l))

-- Lower-tail power series, upper-tail modified Lentz fraction.
-- The complementary probability can lose relative accuracy near zero.
regularized :: Bool -> Double -> Double -> Maybe Double
regularized upper a x
  | not (finite a && finite x) || a <= 0 || x < 0 || a > 1000000 = Nothing
  | x == 0 = Just (if upper then 1 else 0)
  | otherwise = do
  l <- logGamma a
  let finish tailIsUpper y =
        if not (finite y) || y < 0 || y > 1.00000001 then Nothing
        else let r = min 1 y in Just (if upper == tailIsUpper then r else 1-r)
      logWeight = a*log x-x-l
      series k p s =
        if k > 50000 then Nothing
        else let v = p*(x/(a+fromIntegral k))
             in if s+v == s then finish False (exp (logWeight-log a)*s)
                else series (k+1) v (s+v)
      safe t = if abs t < 1.0e-280 then (if t < 0 then -1.0e-280 else 1.0e-280) else t
      frac i b c d h =
        if i > 50000 then Nothing
        else let j = fromIntegral i
                 z = j*(a-j)
                 next = b+2
                 v = 1/safe (next+z*d)
                 u = safe (next+z/c)
                 ratio = u*v
                 out = h*ratio
             in if abs (ratio-1) <= 3.0e-15 then finish True (exp logWeight*out)
                else frac (i+1) next u v out
  if x < a+1 then series 1 1 1
  else let b = (x-a)+1 in frac 1 b 1.0e280 (1/b) (1/b)

gammaP :: Double -> Double -> Maybe Double
gammaP = regularized False
gammaQ :: Double -> Double -> Maybe Double
gammaQ = regularized True

erfc :: Double -> Double
erfc x = 2*normalSurvival (sqrt 2*x)

erf :: Double -> Double
erf x
  | abs x < 0.5 =
    let go i term s =
          if i == 14 then s
          else let t = -term*x*x/fromIntegral i
               in go (i+1) t (s+t/fromIntegral (2*i+1))
    in 1.12837916709551257390*go 1 x x
  | x < 0 = erfc (negate x)-1
  | otherwise = 1-erfc x

erfInv :: Double -> Maybe Double
erfInv x
  | not (finite x) || abs x >= 1 = Nothing
  | abs x < 0.125 =
    let go i y = if i == 0 then y else go (i-1) (y-(erf y-x)*0.886226925452758*exp (y*y))
    in Just (go 3 x)
  | otherwise = fmap (\z -> negate (signum x)*z/sqrt 2) (normalQuantile ((1-abs x)/2))
