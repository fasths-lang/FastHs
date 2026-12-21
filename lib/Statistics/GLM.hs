-- Generalized linear models for finite, dense, full-rank designs.
-- Rows contain predictors only. Offsets are on the linear predictor scale.
module Statistics.GLM
  ( Family(..), Link(..), Control(..), Model, defaultControl, defaultLink
  , glm, fit, coefficients, fitted, linearPredictors, deviance, residualDF
  , dispersion, standardErrors, iterations, converged, predict, predictLink ) where

import FastPrelude
import qualified Data.Vector as V
import qualified Numeric.Distribution as N
import Numeric.Stable (finite,hypot,log1p,expm1)

data Family = Gaussian | Binomial | Poisson | Gamma | InverseGaussian
            | QuasiBinomial | QuasiPoisson deriving (Eq,Show)
data Link = Identity | Log | Logit | Probit | Cloglog | Cauchit
          | Inverse | InverseSquare | Sqrt deriving (Eq,Show)
-- Include intercept, maximum iterations, relative deviance tolerance.
data Control = Control Bool Int Double deriving (Eq,Show)

defaultControl :: Control
defaultControl = Control True 25 1.0e-8

defaultLink :: Family -> Link
defaultLink Gaussian = Identity
defaultLink Gamma = Inverse
defaultLink InverseGaussian = InverseSquare
defaultLink Binomial = Logit
defaultLink QuasiBinomial = Logit
defaultLink _ = Log

data Model = Model Family Link Bool [Double] [Double] [Double] Double Int
                   (Maybe Double) (Maybe [Double]) Int Bool deriving Show

coefficients :: Model -> [Double]
coefficients (Model _ _ _ b _ _ _ _ _ _ _ _) = b

fitted :: Model -> [Double]
fitted (Model _ _ _ _ m _ _ _ _ _ _ _) = m

linearPredictors :: Model -> [Double]
linearPredictors (Model _ _ _ _ _ e _ _ _ _ _ _) = e

deviance :: Model -> Double
deviance (Model _ _ _ _ _ _ d _ _ _ _ _) = d

residualDF :: Model -> Int
residualDF (Model _ _ _ _ _ _ _ df _ _ _ _) = df

dispersion :: Model -> Maybe Double
dispersion (Model _ _ _ _ _ _ _ _ phi _ _ _) = phi

standardErrors :: Model -> Maybe [Double]
standardErrors (Model _ _ _ _ _ _ _ _ _ se _ _) = se

iterations :: Model -> Int
iterations (Model _ _ _ _ _ _ _ _ _ _ n _) = n

converged :: Model -> Bool
converged (Model _ _ _ _ _ _ _ _ _ _ _ ok) = ok

binary :: Family -> Bool
binary f = f == Binomial || f == QuasiBinomial

counted :: Family -> Bool
counted f = f == Poisson || f == QuasiPoisson

supports :: Family -> Link -> Bool
supports f l
  | binary f = elem l [Logit,Probit,Cloglog,Cauchit,Log]
  | counted f = elem l [Log,Identity,Sqrt]
  | otherwise = elem l [Identity,Inverse,Log] || (f == InverseGaussian && l == InverseSquare)

responseOK :: Family -> Double -> Bool
responseOK f y
  | binary f = y >= 0 && y <= 1
  | counted f = y >= 0
  | otherwise = f == Gaussian || y > 0

meanOK :: Family -> Double -> Bool
meanOK f m = finite m && (f == Gaussian || (m > 0 && (not (binary f) || m < 1)))

epsilon :: Double
epsilon = 2.220446049250313e-16

clamp :: Double -> Double
clamp m = max epsilon (min (1-epsilon) m)

initial :: Family -> Link -> Double -> Double -> Double
initial f l y w =
  let m = if binary f then clamp ((w*y+0.5)/(w+1))
          else if counted f then y+0.1 else y
  in case l of
    Logit -> log m-log1p (-m)
    Probit -> maybe (0/0) id (N.normalQuantile m)
    Cauchit -> tan (pi*(m-0.5))
    Cloglog -> log (negate (log1p (-m)))
    Log -> log m
    Inverse -> 1/m
    InverseSquare -> 1/(m*m)
    Sqrt -> sqrt m
    Identity -> m

invLink :: Link -> Double -> Double
invLink l e = case l of
  Identity -> e
  Log -> exp e
  Logit -> clamp (if e >= 0 then 1/(1+exp (-e)) else let t = exp e in t/(1+t))
  Probit -> clamp (N.normalCDF e)
  Cauchit -> clamp (0.5+atan e/pi)
  Cloglog -> clamp (negate (expm1 (negate (exp e))))
  Inverse -> 1/e
  InverseSquare -> 1/sqrt e
  Sqrt -> e*e

derivative :: Link -> Double -> Double -> Double
derivative l e m = case l of
  Identity -> 1
  Log -> m
  Logit -> m*(1-m)
  Probit -> max epsilon (N.normalPDF e)
  Cauchit -> max epsilon (1/(pi*(1+e*e)))
  Cloglog -> max epsilon (exp (e-exp e))
  Inverse -> -(m*m)
  InverseSquare -> -0.5*m*m*m
  Sqrt -> 2*e

variance :: Family -> Double -> Double
variance f m
  | binary f = m*(1-m)
  | counted f = m
  | f == Gamma = m*m
  | f == InverseGaussian = m*m*m
  | otherwise = 1

-- y*log(y/m) - (y-m), using a series near equality. Zero counts
-- contribute m and never enter log. Binomial deviance uses both cells.
distance :: Double -> Double -> Double
distance y m =
  let d = y-m
      t = d/m
  in if y == 0 then m
     else if abs t < 0.001 then d*t*(0.5-t*(1/6-t*(1/12-t*(1/20-t/30))))
     else y*(log y-log m)-d

unitDeviance :: Family -> Double -> Double -> Double
unitDeviance f y m
  | binary f && y == 0 = -2*log1p (-m)
  | binary f && y == 1 = -2*log m
  | binary f = 2*(distance y m+distance (1-y) (1-m))
  | counted f = 2*distance y m
  | f == Gamma =
      let t = (y-m)/m
      in if abs t < 0.001 then t*t*(1-t*(2/3-t*(0.5-t*(0.4-t/3))))
         else 2*(t-(log y-log m))
  | f == InverseGaussian = ((y-m)/m)*((y-m)/m)/y
  | otherwise = (y-m)*(y-m)

type Vec = V.Vector Double
type Design = V.Vector Vec

design :: Bool -> Int -> [[Double]] -> Maybe Design
design intercept p rows =
  let row r = V.fromList (if intercept then 1:r else r)
      x = V.fromList (map row rows)
  in if all (\r -> V.length r == p && all finite (V.toList r)) (V.toList x)
     then Just x else Nothing

linear :: Design -> Vec -> Vec -> Vec
linear x off b =
  let dot r j acc = if j == V.length b then acc
                    else dot r (j+1) (acc+r V.! j*b V.! j)
  in V.generate (V.length x) (\i -> dot (x V.! i) 0 (off V.! i))

predictLink :: Model -> [[Double]] -> [Double] -> Maybe [Double]
predictLink (Model _ _ intercept b _ _ _ _ _ _ _ _) rows offsets = do
  x <- design intercept (length b) rows
  if length offsets /= V.length x then Nothing
  else let e = V.toList (linear x (V.fromList offsets) (V.fromList b))
       in if all finite e then Just e else Nothing

predict :: Model -> [[Double]] -> [Double] -> Maybe [Double]
predict model@(Model f l _ _ _ _ _ _ _ _ _ _) rows offsets = do
  e <- predictLink model rows offsets
  let m = map (invLink l) e
  if all (meanOK f) m then Just m else Nothing

-- Append one weighted row to [R | Q'z] with Givens rotations. Only the
-- private triangle and one temporary row are overwritten. Do not form X'WX.
insertRow :: Int -> Vec -> Double -> Double -> [Double] -> [Double]
insertRow p row scale target buf =
  let stride = p+1
      base = p*stride
      fill j b = if j == p then primListPoke b (base+p) (scale*target)
                 else fill (j+1) (primListPoke b (base+j) (scale*row V.! j))
      rotate k b =
        if k == p then b
        else let start = k*stride
                 a = primPackedAt b (start+k)
                 t = primPackedAt b (base+k)
                 s2 = a*a+t*t
                 r = if s2 >= 2.2250738585072014e-308 && finite s2 then sqrt s2 else hypot a t
                 c = a/r
                 s = t/r
                 sweep j u =
                   if j > p then u
                   else let v = primPackedAt u (start+j)
                            w = primPackedAt u (base+j)
                            u1 = primListPoke u (start+j) (c*v+s*w)
                        in sweep (j+1) (primListPoke u1 (base+j) (c*w-s*v))
             in if t == 0 then rotate (k+1) b
                else rotate (k+1) (sweep (k+1) (primListPoke b (start+k) r))
  in rotate 0 (fill 0 buf)

working :: Family -> Link -> Int -> Design -> Vec -> Vec -> Vec -> Vec -> Vec -> Maybe [Double]
working f l p x y weights off eta mu =
  let n = V.length x
      loop i buf =
        if i == n then Just buf
        else if weights V.! i == 0 then loop (i+1) buf
        else let e = eta V.! i
                 m = mu V.! i
                 d = derivative l e m
                 scale = sqrt (weights V.! i/variance f m)*abs d
                 z = e-off V.! i+(y V.! i-m)/d
             in if not (finite e && meanOK f m && finite scale && scale > 0 && finite z) then Nothing
                else loop (i+1) (insertRow p (x V.! i) scale z buf)
  in loop 0 (V.toList (V.replicate ((p+1)*(p+1)) 0))

-- Compare each pivot with its own column norm to allow different units.
backsolve :: Int -> [Double] -> Int -> Maybe Vec
backsolve p r rhs =
  let at i j = primPackedAt r (i*(p+1)+j)
      go i b =
        if i < 0 then Just (V.fromList b)
        else let col j s = if j > i then s else col (j+1) (max s (abs (at j i)))
                 sub j t = if j == p then t else sub (j+1) (t-at i j*primPackedAt b j)
                 h = if rhs == p then at i p else if rhs == i then 1 else 0
                 u = sub (i+1) h/at i i
             in if at i i <= 1.0e-11*col 0 0 || not (finite u) then Nothing
                else go (i-1) (primListPoke b i u)
  in go (p-1) (primListAlloc p)

-- diag(R^-1 R^-T) consists of the squared row norms of R^-1.
errors :: Int -> [Double] -> Double -> Maybe [Double]
errors p r phi =
  let go j norms =
        if j == p then
          let se = map (*sqrt phi) (V.toList norms)
          in if all finite se then Just se else Nothing
        else do
          col <- backsolve p r j
          go (j+1) (V.generate p (\i -> hypot (norms V.! i) (col V.! i)))
  in go 0 (V.replicate p 0)

loss :: Family -> Vec -> Vec -> Vec -> Double
loss f y weights mu =
  let go i s =
        if i == V.length y then s
        else let m = mu V.! i
             in if not (meanOK f m) then 0/0
                else if weights V.! i == 0 then go (i+1) s
                else go (i+1) (s+weights V.! i*unitDeviance f (y V.! i) m)
  in go 0 0

estimate :: Family -> Int -> Vec -> Vec -> Vec -> Maybe Double
estimate f df y weights mu =
  let go i s =
        if i == V.length y then s/fromIntegral df
        else if weights V.! i == 0 then go (i+1) s
        else let m = mu V.! i
                 d = y V.! i-m
             in go (i+1) (s+weights V.! i*d*d/variance f m)
  in if f == Poisson || f == Binomial then Just 1
     else if df <= 0 then Nothing
     else let phi = go 0 0 in if finite phi then Just phi else Nothing

-- Coefficients and uncertainty use the last weighted QR, as in glm.fit.
-- Invalid trial means trigger step halving. A finite iteration-limit fit
-- remains inspectable, with converged=False.
fit :: Family -> Link -> Control -> [[Double]] -> [Double] -> [Double] -> [Double] -> Maybe Model
fit f l (Control intercept limit tol) rows ys ws offsets =
  let n = length ys
      p = (if intercept then 1 else 0)+case rows of
        [] -> 0
        (r:_) -> length r
      y = V.fromList ys
      w = V.fromList ws
      off = V.fromList offsets
      df = length (filter (>0) ws)-p
      iterateFit x i previous eta mu old = do
        r <- working f l p x y w off eta mu
        beta <- backsolve p r p
        let trial remaining b =
              let e = linear x off b
                  m = V.map (invLink l) e
                  dev = loss f y w m
                  -- Gaussian identity has constant weights. Its first
                  -- least-squares solution is already the fixed point.
                  done = (f == Gaussian && l == Identity) || abs (old-dev) < tol*(0.1+abs dev)
              in if not (finite dev && all finite (V.toList e)) then
                   if i == 1 || remaining == 0 then Nothing
                   else trial (remaining-1) (V.generate p (\j -> 0.5*b V.! j+0.5*previous V.! j))
                 else if done || i == limit then
                   let phi = estimate f df y w m
                       se = phi >>= errors p r
                   in Just (Model f l intercept (V.toList b) (V.toList m) (V.toList e) dev df phi se i done)
                 else iterateFit x (i+1) b e m dev
        trial 25 beta
  in if not (supports f l && finite tol && tol > 0) || limit < 1 || n < 1 || p < 1 ||
        df < 0 || p+1 > quot (quot maxBound 8) (p+1) ||
        length rows /= n || length ws /= n || length offsets /= n ||
        not (all finite offsets && all (\a -> finite a && a >= 0) ws &&
             all (\a -> finite a && responseOK f a) ys) then Nothing
     else do
       x <- design intercept p rows
       let start = V.generate n (\i -> initial f l (y V.! i) (w V.! i))
           mu = V.map (invLink l) start
           old = loss f y w mu
       if not (finite old) then Nothing else iterateFit x 1 (V.replicate p 0) start mu old

glm :: Family -> [[Double]] -> [Double] -> Maybe Model
glm f rows ys =
  let n = length ys
  in fit f (defaultLink f) defaultControl rows ys (replicate n 1) (replicate n 0)
