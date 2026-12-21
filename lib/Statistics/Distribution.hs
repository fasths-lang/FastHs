-- R-style central distributions. Gamma uses shape and RATE. Geometric and
-- negative binomial count failures. All four operations share one domain check.
module Statistics.Distribution
  ( Distribution(..), valid, density, logDensity, cdf, survival, quantile
  , upperQuantile, sample, draws, densities, probabilities, quantiles ) where

import FastPrelude
import Numeric.Stable (finite,checked,log1p,expm1)
import qualified Numeric.Distribution as N
import Math.Special (logGamma,logBeta,gammaP,gammaQ)
import Crypto.Random (StdGen)
import qualified Data.Vector as V

data Distribution
  = Normal Double Double | LogNormal Double Double | Uniform Double Double
  | Exponential Double | Logistic Double Double | Cauchy Double Double
  | Weibull Double Double | Gamma Double Double | ChiSquare Double
  | Beta Double Double | Student Double | Fisher Double Double
  | Poisson Double | Binomial Int Double | Geometric Double
  | NegBinomial Double Double | Hypergeometric Int Int Int
  deriving (Eq,Show)

positive :: Double -> Bool
positive a = a > 0 && finite a

unit :: Double -> Bool
unit p = p >= 0 && p <= 1 && finite p

valid :: Distribution -> Bool
valid (Normal m s) = finite m && positive s
valid (LogNormal m s) = finite m && positive s
valid (Uniform a b) = finite a && finite b && positive (b-a)
valid (Exponential r) = positive r
valid (Logistic m s) = finite m && positive s
valid (Cauchy m s) = finite m && positive s
valid (Weibull a s) = positive a && positive s
valid (Gamma a r) = positive a && positive r
valid (ChiSquare k) = positive (k/2)
valid (Beta a b) = positive a && positive b
valid (Student k) = positive (k/2)
valid (Fisher m n) = positive (m/2) && positive (n/2)
valid (Poisson r) = r >= 0 && finite r
valid (Binomial n p) = n >= 0 && n <= 9007199254740991 && unit p
valid (Geometric p) = p > 0 && unit p
valid (NegBinomial r p) = positive r && p > 0 && unit p
valid (Hypergeometric m n k) =
  m >= 0 && n >= 0 && m <= 9007199254740991-n && k >= 0 && k <= m+n

inf :: Double
inf = 1/0

-- The limits at the support boundary include +Infinity for singular densities.
powerLog :: Double -> Double -> Double
powerLog a x = if a == 0 then 0 else a*log x

logChoose :: Int -> Int -> Maybe Double
logChoose n k =
  let r = min k (n-k)
  in if r == 0 then Just 0
     else do
       b <- logBeta (fromIntegral r) (fromIntegral (n-r)+1)
       checked (negate b-log (fromIntegral r))

mass :: Distribution -> Int -> Maybe Double
mass (Poisson r) k =
  if r == 0 then Just (if k == 0 then 0 else -inf)
  else do
    l <- logGamma (fromIntegral k+1)
    Just (fromIntegral k*log r-r-l)
mass (Binomial n p) k =
  if k > n then Just (-inf)
  else do
    b <- logChoose n k
    Just (b+powerLog (fromIntegral k) p+if k == n then 0 else fromIntegral (n-k)*log1p (-p))
mass (Geometric p) k = Just (log p+if k == 0 then 0 else fromIntegral k*log1p (-p))
mass (NegBinomial r p) k =
  if k == 0 then Just (r*log p)
  else do
    b <- logBeta r (fromIntegral k+1)
    Just (negate b-log (r+fromIntegral k)+r*log p+fromIntegral k*log1p (-p))
mass (Hypergeometric m n drawsN) k =
  if k > min m drawsN || k < drawsN-n then Just (-inf)
  else do
    a <- logChoose m k
    b <- logChoose n (drawsN-k)
    c <- logChoose (m+n) drawsN
    Just (a+b-c)
mass _ _ = Nothing

standard :: Double -> Double -> Double -> Double
standard x m s =
  let dx = x-m in if finite dx then dx/s else x/s-m/s

logNormal :: Double -> Double -> Double -> Double
logNormal x m s =
  let z = standard x m s in -0.91893853320467274178-log s-(0.5*z)*z

logD :: Distribution -> Double -> Maybe Double
logD (Normal m s) x = Just (logNormal x m s)
logD (LogNormal m s) x = Just (if x <= 0 then -inf else logNormal (log x) m s-log x)
logD (Uniform a b) x = Just (if x < a || x > b then -inf else negate (log (b-a)))
logD (Exponential r) x = Just (if x < 0 then -inf else log r-r*x)
logD (Logistic m s) x =
  let z = abs (standard x m s) in Just (-z-log s-2*log1p (exp (-z)))
logD (Cauchy m s) x =
  let z = abs (standard x m s)
  in Just (negate (log pi)-log s-if z > 1.0e150 then 2*log z else log1p (z*z))
logD (Weibull a s) x =
  if x < 0 then Just (-inf)
  else if x == 0 then Just (powerLog (a-1) 0-log s)
  else let l = log x-log s
           t = exp (a*l)
       in Just (if isInfinite t then -inf else log a-log s+(a-1)*l-t)
logD (Gamma a r) x =
  if x < 0 then Just (-inf)
  else do
    l <- logGamma a
    Just (a*log r-l+powerLog (a-1) x-r*x)
logD (ChiSquare k) x = logD (Gamma (k/2) 0.5) x
logD (Beta a b) x =
  if x < 0 || x > 1 then Just (-inf)
  else do
    l <- logBeta a b
    Just (powerLog (a-1) x-l+if b == 1 then 0 else (b-1)*log1p (-x))
logD (Student k) x = do
  b <- logBeta (k/2) 0.5
  let z = abs x/sqrt k
  Just (negate b-0.5*log k-(k+1)/2*(if z > 1.0e150 then 2*log z else log1p (z*z)))
logD (Fisher m n) x =
  if x < 0 then Just (-inf)
  else do
    b <- logBeta (m/2) (n/2)
    let l = log m-log n
        z = l+log x
    Just ((m/2)*l+powerLog (m/2-1) x-b-((m+n)/2)*(max 0 z+log1p (exp (negate (abs z)))))
logD d x =
  if x < 0 then Just (-inf)
  else if x > 9007199254740991 then Nothing
  else let k = floor x :: Int in if x == fromIntegral k then mass d k else Just (-inf)

logDensity :: Distribution -> Double -> Maybe Double
logDensity d x =
  if not (valid d) || isNaN x then Nothing
  else if isInfinite x then Just (-inf)
  else do
    y <- logD d x
    if isNaN y then Nothing else Just y

density :: Distribution -> Double -> Maybe Double
density d x = fmap exp (logDensity d x)

-- Continued fraction for I_x(a,b), evaluated on the better-conditioned side.
-- Carry 1-x independently for ratios where x itself can round to 1.
fraction :: Double -> Double -> Double -> Maybe Double
fraction a b x =
  let safe v = if abs v < 1.0e-280 then (if v < 0 then -1.0e-280 else 1.0e-280) else v
      initD = 1/safe (1-x*((a+b)/(a+1)))
      go i c d h =
        let j = fromIntegral i
            t = a+2*j
            e = (j/(t-1))*((b-j)/t)*x
            f = negate ((a+j)/t)*((a+b+j)/(t+1))*x
            c1 = safe (1+e/c)
            d1 = 1/safe (1+e*d)
            c2 = safe (1+f/c1)
            d2 = 1/safe (1+f*d1)
            delta = c2*d2
            y = h*(c1*d1)*delta
        in if i > 20000 || not (finite y) then Nothing
           else if abs (delta-1) <= 1.0e-15 then Just y else go (i+1) c2 d2 y
  in go 1 1 initD initD

prob :: Bool -> Double -> Maybe Double
prob invert p =
  if not (finite p) || p < -1.0e-12 || p > 1.000000000001 then Nothing
  else let q = min 1 (max 0 p) in Just (if invert then 1-q else q)

incBeta :: Bool -> Double -> Double -> Double -> Double -> Maybe Double
incBeta up a b x y
  | x <= 0 = prob up 0
  | y <= 0 = prob up 1
  | otherwise = do
      lb <- logBeta a b
      let flipSide = x > (a+1)/(a+b+2)
          u = if flipSide then b else a
          v = if flipSide then a else b
          w = if flipSide then y else x
          lx = if x < 0.5 then log x else log1p (-y)
          ly = if y < 0.5 then log y else log1p (-x)
      cf <- fraction u v w
      let z = (a*lx+b*ly-lb)+(log cf-log u)
      if up == flipSide then prob False (exp z) else prob False (negate (expm1 z))

-- For an extreme ratio z/(1+z), the ratio itself can underflow while
-- I_x(a,b) is still representable. When log(z)<-600 the first omitted
-- relative correction is O((a+b)*exp(-600)). Reject unbounded shapes.
tinyBeta :: Bool -> Double -> Double -> Double -> Maybe Double
tinyBeta up a b lz =
  if a+b > 1.0e200 then Nothing
  else do
    lb <- logBeta a b
    let z = a*lz-log a-lb
    prob False (if up then negate (expm1 z) else exp z)

-- Start at the cut and advance outwards by the ratio of consecutive masses.
hyperTail :: Bool -> Distribution -> Int -> Int -> Int -> Int -> Maybe Double
hyperTail up dist m n k i =
  let lo = max 0 (k-n)
      hi = min k m
      smallRight = fromIntegral i >= fromIntegral k*fromIntegral m/fromIntegral (m+n)
      j = if smallRight then i+1 else i
      step t term s =
        if term == 0 || (if smallRight then t >= hi else t <= lo) then s
        else let ratio a b c e = (fromIntegral a/fromIntegral c)*(fromIntegral b/fromIntegral e)
                 v = term*(if smallRight then ratio (m-t) (k-t) (t+1) (n-k+t+1)
                           else ratio t (n-k+t) (m-t+1) (k-t+1))
             in if s+v == s then s
                else step (if smallRight then t+1 else t-1) v (s+v)
  in if i < lo then prob up 0 else if i >= hi then prob up 1
     else do
       l <- mass dist j
       prob (up /= smallRight) (step j (exp l) (exp l))

discreteTail :: Bool -> Distribution -> Int -> Maybe Double
discreteTail up (Poisson r) i =
  if r == 0 then prob up 1
  else (if up then gammaP else gammaQ) (fromIntegral i+1) r
discreteTail up (Binomial n p) i =
  if i >= n then prob up 1
  else incBeta (not up) (fromIntegral i+1) (fromIntegral (n-i)) p (1-p)
discreteTail up (Geometric p) i =
  let z = (fromIntegral i+1)*log1p (-p)
  in Just (if up then exp z else negate (expm1 z))
discreteTail up (NegBinomial r p) i = incBeta up r (fromIntegral i+1) p (1-p)
discreteTail up d@(Hypergeometric m n k) i = hyperTail up d m n k i
discreteTail _ _ _ = Nothing

tails :: Bool -> Distribution -> Double -> Maybe Double
tails up (Normal m s) x =
  let z = standard x m s in Just (N.normalCDF (if up then -z else z))
tails up (LogNormal m s) x =
  if x <= 0 then prob up 0 else tails up (Normal m s) (log x)
tails up (Uniform a b) x =
  if x <= a then prob up 0 else if x >= b then prob up 1
  else Just ((if up then b-x else x-a)/(b-a))
tails up (Exponential r) x =
  if x <= 0 then prob up 0 else Just (if up then exp (-r*x) else negate (expm1 (-r*x)))
tails up (Logistic m s) x =
  let z = standard x m s
      e = exp (negate (abs z))
  in Just (if up == (z < 0) then 1/(1+e) else e/(1+e))
tails up (Cauchy m s) x =
  let z = standard x m s
  in if z == 0 then Just 0.5 else prob (up == (z < 0)) (atan (1/abs z)/pi)
tails up (Weibull a s) x =
  if x <= 0 then prob up 0 else tails up (Exponential 1) (exp (a*(log x-log s)))
tails up (Gamma a r) x =
  if x <= 0 then prob up 0 else if isInfinite (r*x) then prob up 1
  else (if up then gammaQ else gammaP) a (r*x)
tails up (ChiSquare k) x = tails up (Gamma (k/2) 0.5) x
tails up (Beta a b) x = incBeta up a b x (1-x)
tails up (Student k) x =
  if x == 0 then Just 0.5
  else do
    let z = abs x/sqrt k
        t = 1/(1+z*z)
        y = 1/(1+(1/z)*(1/z))
    b <- if z > 1.0e131 then tinyBeta False (k/2) 0.5 (log k-2*log (abs x))
         else incBeta False (k/2) 0.5 t y
    prob (up == (x < 0)) (b/2)
tails up (Fisher m n) x =
  if x <= 0 then prob up 0
  else let z = log m-log n+log x
       in if z < -600 then tinyBeta up (m/2) (n/2) z
          else if z > 600 then tinyBeta (not up) (n/2) (m/2) (-z)
          else if not (finite (m/n) && finite (n/m))
               then incBeta up (m/2) (n/2) (1/(1+exp (-z))) (1/(1+exp z))
               else incBeta up (m/2) (n/2) (1/(1+(n/m)/x)) (1/(1+(m/n)*x))
tails up d x =
  if x < 0 then prob up 0
  else if x > 9007199254740991 then Nothing
  else discreteTail up d (floor x)

tailProb :: Bool -> Distribution -> Double -> Maybe Double
tailProb up d x =
  if not (valid d) || isNaN x then Nothing
  else if isInfinite x then prob up (if x > 0 then 1 else 0)
  else tails up d x

cdf :: Distribution -> Double -> Maybe Double
cdf = tailProb False

survival :: Distribution -> Double -> Maybe Double
survival = tailProb True

support :: Distribution -> (Double,Double)
support (Uniform a b) = (a,b)
support (Normal _ _) = (-inf,inf)
support (Student _) = (-inf,inf)
support (Cauchy _ _) = (-inf,inf)
support (Logistic _ _) = (-inf,inf)
support (Beta _ _) = (0,1)
support (Poisson 0) = (0,0)
support (Geometric 1) = (0,0)
support (NegBinomial _ 1) = (0,0)
support (Binomial n _) = (0,fromIntegral n)
support (Hypergeometric m n k) = (fromIntegral (max 0 (k-n)),fromIntegral (min m k))
support _ = (0,inf)

discrete :: Distribution -> Bool
discrete (Binomial _ _) = True
discrete (Poisson _) = True
discrete (NegBinomial _ _) = True
discrete (Geometric _) = True
discrete (Hypergeometric _ _ _) = True
discrete _ = False

-- Bracket positive solutions by expanding the exponent. Bisect the nonnegative IEEE
-- encodings to get relative resolution even very close to zero (<=63 steps).
inverse :: Bool -> Distribution -> Double -> Maybe Double
inverse up d p =
  let integral = discrete d
      enough x = do
        z <- tails up d x
        -- Permit rounding at an exact discrete CDF jump, relative to the
        -- smaller tail. Continuous quantiles still use the unmodified cut.
        let fuzz = if integral then p*1.4210854715202004e-14 else 0
        return (if up then z <= p+fuzz else z >= p-fuzz)
      mid l h = if integral then fromIntegral (floor (l+(h-l)/2) :: Int)
                else f64FromBits (f64ToBits l+quot (f64ToBits h-f64ToBits l) 2)
      search l h =
        let x = mid l h
        in if x <= l || x >= h then Just h
           else do
             ok <- enough x
             if ok then search l x else search x h
      limit = if integral then 9007199254740991 else f64FromBits 9218868437227405311
      grow l h = case enough h of
        Nothing -> Nothing
        Just True -> search l h
        Just False ->
          if h >= limit then Nothing
          else grow h (min limit (if integral || h < 2 then h*2 else h*h))
  in if integral then do
       ok <- enough 0
       if ok then Just 0 else grow 0 1
     else grow 0 1

-- Invert the smaller normal tail directly. A log-scale seed matches both
-- the linear central and square-root tail regimes. Halley iterations avoid
-- paying for a full bisection per draw. Retain the bracketed fallback.
normalCut :: Double -> Maybe Double
normalCut t =
  let u = -2*log (2*t)
      start = if u < 0.01 then (0.5-t)*2.5066282746310005 else sqrt (u-log1p u)
      go i z =
        let diff = (N.normalSurvival z-t)/N.normalPDF z
            next = z+diff/(1-0.5*z*diff)
        in if abs diff <= 2.0e-15*(1+z) then checked next
           else if i == 0 || not (finite next) then fmap negate (N.normalQuantile t)
           else go (i-1) next
  in if t == 0.5 then Just 0
     else if t < 1.0e-280 then fmap negate (N.normalQuantile t)
     else go 4 start

-- For interior probabilities, t is always the smaller, directly supplied tail.
interior :: Bool -> Distribution -> Double -> Maybe Double
interior up d t =
  let sign = if up then 1 else -1
      z = if up then negate (log t) else negate (log1p (-t))
  in case d of
    Uniform a b -> checked (if up then b-t*(b-a) else a+t*(b-a))
    Normal m s -> normalCut t >>= (\q -> checked (m+sign*s*q))
    LogNormal m s -> interior up (Normal m s) t >>= (\q -> checked (exp q))
    Logistic m s -> checked (m+sign*s*(log1p (-t)-log t))
    Cauchy m s -> checked (m+sign*s*(if t > 0.25 then tan (pi*(0.5-t)) else 1/tan (pi*t)))
    Exponential r -> checked (z/r)
    Weibull a s -> checked (s*exp (log z/a))
    Student _ -> if t == 0.5 then Just 0 else fmap (sign*) (inverse True d t)
    _ -> inverse up d t

qTail :: Bool -> Distribution -> Double -> Maybe Double
qTail up d p =
  if not (valid d && unit p) then Nothing
  else if p == 0 || p == 1 then Just (if up == (p == 0) then snd (support d) else fst (support d))
  else if p > 0.5 then interior (not up) d (1-p) else interior up d p

quantile :: Distribution -> Double -> Maybe Double
quantile = qTail False

upperQuantile :: Distribution -> Double -> Maybe Double
upperQuantile = qTail True

-- Reproducible simulation with an explicit generator; no process-global seed.
sample :: Distribution -> StdGen -> Maybe (Double,StdGen)
sample d g =
  let (p,h) = N.uniformOpen g
  in do
    x <- quantile d p
    return (x,h)

draws :: Distribution -> Int -> StdGen -> Maybe ([Double],StdGen)
draws d n seed =
  let go i g xs =
        if i == n then Just (xs,g)
        else case sample d g of
          Nothing -> Nothing
          Just (x,h) -> go (i+1) h (primListPoke xs i x)
  in if n < 0 || n > quot maxBound 8 || not (valid d) then Nothing
     else if n == 0 then Just ([],seed) else go 0 seed (primListAlloc n)

batch :: (Distribution -> Double -> Maybe Double) -> Distribution -> [Double] -> Maybe [Double]
batch f d xs =
  let v = V.fromList xs
      n = V.length v
      go i buf =
        if i == n then Just buf
        else case f d (v V.! i) of
          Nothing -> Nothing
          Just y -> go (i+1) (primListPoke buf i y)
  in if not (valid d) then Nothing
     else if n == 0 then Just [] else go 0 (primListAlloc n)

-- Split exp(x) at the nearest multiple of log(2)/64. The low six bits
-- of the rounded integer select a mantissa. Add its quotient to the
-- exponent field. For |z| <= 8 the result is always normal.
gaussianExp :: V.Vector Int -> Double -> Double
gaussianExp table z =
  let x = (-0.5*z)*z
      bits = x*92.33248261689366+6755399441055744
      k = bits-6755399441055744
      idx = f64ToBits bits
      scale = f64FromBits (table V.! (andI idx 63)+shlI (shrI idx 6) 52)
      r = (x-k*(0.69314718036912381649/64))-k*(1.9082149292705877e-10/64)
      u = r*r
  in scale*((1+r)+u*((0.5+r*(1/6))+u*((1/24+r*(1/120))+u*(1/720))))

scaledTail :: Double -> Double
scaledTail x =
  let r = (x-2)/(x+4)
      u = r*r
      v = u*u
      a = 0.1681020012231706-r*0.3764296677305488
      b = 0.3908283479032296-r*0.2900375866944649
      c = 0.14192281848592142-r*0.03255189218958195
      d = r*0.006432015344192007-0.007656671226638456
      e = 0.00044462720378729814-r*0.001181933460200818
      f = r*0.00023667185550157882-0.0001071288935996896
      g = 5.462504657784449e-5-r*4.455332556321467e-5
      h = r*5.002931964758274e-6-2.3109268021995465e-5
      j = 7.383040230066784e-6+r*1.0309319356595541e-6
      k = -1.4537267164536163e-6-r*6.299128546928697e-7
  in (a+u*b)+v*((c+u*d)+v*((e+u*f)+v*((g+u*h)+v*(j+u*k))))

-- T(x) = exp(x^2/2) Phi(-x) obeys T' = x*T - 1/sqrt(2*pi).
-- Cache degree-seven Taylor coefficients on a 1/32 grid for long lists.
-- On x >= 0, |T^(8)| <= T^(8)(0) = 105/2 by the integral representation
-- of T. The truncation error at distance <= 1/64 is below 4.7e-18.
tailTable :: Int -> V.Vector Double
tailTable n =
  let go i buf =
        if i == n then V.fromList buf
        else let z = fromIntegral i/32
                 a = if i == 0 then 0.5 else scaledTail z
                 b = z*a-0.39894228040143268
                 step k u v t =
                   if k == 8 then t
                   else let w = (u+z*v)/fromIntegral k
                        in step (k+1) v w (primListPoke t (8*i+k) w)
             in go (i+1) (step 2 a b (primListPoke (primListPoke buf (8*i) a) (8*i+1) b))
  in if n == 0 then V.fromList [] else go 0 (primListAlloc (8*n))

lookupTail :: V.Vector Double -> Double -> Double
lookupTail t x =
  let bias = 6755399441055744
      cell = x*32+bias
      j = f64ToBits cell-f64ToBits bias
      r = x-(cell-bias)*(1/32)
      u = r*r
      f k = t V.! (j*8+k)
  in ((f 0+r*f 1)+u*(f 2+r*f 3))+u*u*((f 4+r*f 5)+u*(f 6+r*f 7))

normalBatch :: Bool -> Double -> Double -> [Double] -> Maybe [Double]
normalBatch cumulative m s xs =
  let v = V.fromList xs
      n = V.length v
      inv = 1/s
      factor = 0.39894228040143268/s
      law = Normal m s
      scalar = if cumulative then cdf else density
      exps = V.generate 64 (\i -> f64ToBits (exp (fromIntegral i*(0.6931471805599453/64))))
      useTable = cumulative && n >= 8192
      table = tailTable (if useTable then 257 else 0)
      at z =
        let e = gaussianExp exps z
        in if not cumulative then e*factor
           else if z == 0 then 0.5
           else let t = if useTable then lookupTail table (abs z) else scaledTail (abs z)
                    q = t*e
                in if z < 0 then q else 1-q
      go i buf =
        if i == n then Just buf
        else let x = v V.! i
                 z = (x-m)*inv
             in if abs z <= 8 then go (i+1) (primListPoke buf i (at z))
                else case scalar law x of
                  Nothing -> Nothing
                  Just y -> go (i+1) (primListPoke buf i y)
  in if not (valid law) then Nothing
     else if n == 0 then Just []
     else if n < 64 || not (finite inv) || inv < 2.2250738585072014e-308 then batch scalar law xs
     else go 0 (primListAlloc n)

densities :: Distribution -> [Double] -> Maybe [Double]
densities (Normal m s) = normalBatch False m s
densities d = batch density d

probabilities :: Distribution -> [Double] -> Maybe [Double]
probabilities (Normal m s) = normalBatch True m s
probabilities d = batch cdf d

quantiles :: Distribution -> [Double] -> Maybe [Double]
quantiles = batch quantile
