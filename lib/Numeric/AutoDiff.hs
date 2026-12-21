-- One forward sweep. Seed several inputs to get a directional derivative.
-- Tangents at a kink or outside the differentiable domain are NaN.
module Numeric.AutoDiff
  ( Dual(..), constant, valueAndDerivative, diff, sumDerivatives, directional
  , sumDerivativesFast, sumQuotientDerivatives, divideDirect, gradient, jacobian ) where

import FastPrelude
import qualified Data.Vector as V
import Numeric.Stable (hypot)

data Dual = Dual Double Double deriving (Eq,Show)

constant :: Double -> Dual
constant x = Dual x 0

instance Num Dual where
  Dual a u + Dual b v = Dual (a+b) (u+v)
  Dual a u - Dual b v = Dual (a-b) (u-v)
  Dual a u * Dual b v = Dual (a*b) (a*v+u*b)
  negate (Dual a u) = Dual (negate a) (negate u)
  abs (Dual a u) = Dual (abs a) (if a == 0 then 0/0 else signum a*u)
  signum (Dual a _) = Dual (signum a) (if a == 0 || isNaN a then 0/0 else 0)
  fromInteger n = constant (fromInteger n)

instance Fractional Dual where
  Dual a u / Dual b v =
    let x = a/b in Dual x ((u-x*v)/b)
  fromRational r = constant (fromRational r)
  fromDecimal s = constant (fromDecimal s)

-- Direct quotient rule for well-scaled inputs. If only the tangent is
-- used, this needs one division. Use (/) for a wider dynamic range:
-- b*b, u*b and v*a must not overflow or lose precision to underflow.
divideDirect :: Dual -> Dual -> Dual
divideDirect (Dual a u) (Dual b v) = Dual (a/b) ((u*b-v*a)/(b*b))

instance Floating Dual where
  pi = constant pi
  exp (Dual x d) = let v = exp x in Dual v (v*d)
  log (Dual x d) = Dual (log x) (if x > 0 then d/x else 0/0)
  sqrt (Dual x d) = let v = sqrt x in Dual v (d/(2*v))
  sin (Dual x d) = Dual (sin x) (cos x*d)
  cos (Dual x d) = Dual (cos x) (negate (sin x)*d)
  tan (Dual x d) = let y = tan x in Dual y ((1+y*y)*d)
  asin (Dual x d) = Dual (asin x) (d/sqrt ((1-x)*(1+x)))
  acos (Dual x d) = Dual (acos x) (negate d/sqrt ((1-x)*(1+x)))
  atan (Dual x d) = Dual (atan x) (if abs x <= 1 then d/(1+x*x) else (d/x)/(x+1/x))
  sinh (Dual x d) = Dual (sinh x) (cosh x*d)
  cosh (Dual x d) = Dual (cosh x) (sinh x*d)
  tanh (Dual x d) =
    let y = tanh x
        z = exp (negate (abs x))
        w = (2*z)/(1+z*z)
    in Dual y (if abs x < 1 then (1-y)*(1+y)*d else (d*w)*w)
  asinh (Dual x d) = Dual (asinh x) (d/hypot 1 x)
  acosh (Dual x d) = Dual (acosh x) ((d/sqrt (x-1))/sqrt (x+1))
  atanh (Dual x d) = Dual (atanh x) (if abs x < 1 then d/((1-x)*(1+x)) else 0/0)

valueAndDerivative :: (Dual -> Dual) -> Double -> (Double,Double)
valueAndDerivative f x = case f (Dual x 1) of
  Dual y d -> (y,d)

diff :: (Dual -> Dual) -> Double -> Double
diff f x = case f (Dual x 1) of
  Dual _ d -> d

directional :: ([Dual] -> Dual) -> [Double] -> [Double] -> Maybe (Double,Double)
directional f xs ds =
  if length xs /= length ds then Nothing
  else case f (zipWith Dual xs ds) of
    Dual y d -> Just (y,d)

-- Expose eight independent evaluations, with one left-to-right sum.
-- The tail never calls input outside [0,n).
sumDerivatives :: (Dual -> Dual) -> (Int -> Double) -> Int -> Double
sumDerivatives f input n =
  let rest i s = if i >= n then s else rest (i+1) (s+diff f (input i))
      go i s =
        if i >= n then s
        else if n-i < 8 then rest i s
        else go (i+8) (s+diff f (input i)+diff f (input (i+1))
                        +diff f (input (i+2))+diff f (input (i+3))
                        +diff f (input (i+4))+diff f (input (i+5))
                        +diff f (input (i+6))+diff f (input (i+7)))
  in go 0 0

-- Eight independent streams allow SIMD without fast-math. The final
-- reduction is deliberately a different addition order from sumDerivatives.
sumDerivativesFast :: (Dual -> Dual) -> (Int -> Double) -> Int -> Double
sumDerivativesFast f input n =
  -- Expose the index bound to the vectorizer. x86-64 AVX2 converts
  -- four signed 32-bit indices to Double in a single instruction.
  if n <= 2147483648 then sumLanes (\i -> diff f (input (andI i 2147483647))) n
  else sumLanes (\i -> diff f (input i)) n

sumLanes :: (Int -> Double) -> Int -> Double
sumLanes at n =
  -- Keep both loops straight-line so LLVM can vectorize across lanes.
  -- Pair updates only when there is an even number of full blocks.
  let end = andI n (-16)
      end8 = andI n (-8)
      rest i s = if i >= n then s else rest (i+1) (s+at i)
      single i a b c d e h j k =
        if i == end8 then rest i (a+b+c+d+e+h+j+k)
        else single (i+8) (a+at i) (b+at (i+1)) (c+at (i+2)) (d+at (i+3))
                          (e+at (i+4)) (h+at (i+5)) (j+at (i+6)) (k+at (i+7))
      go i a b c d e h j k =
        if i == end then rest i (a+b+c+d+e+h+j+k)
        else go (i+16) (a+at i+at (i+8)) (b+at (i+1)+at (i+9))
                       (c+at (i+2)+at (i+10)) (d+at (i+3)+at (i+11))
                       (e+at (i+4)+at (i+12)) (h+at (i+5)+at (i+13))
                       (j+at (i+6)+at (i+14)) (k+at (i+7)+at (i+15))
  in if n <= 0 then 0
     else if end == end8 then go 0 0 0 0 0 0 0 0 0
     else single 0 0 0 0 0 0 0 0 0

-- Terminal quotient, supplied as a pair to preserve shared intermediate
-- expressions. Reuse one reciprocal, never square the denominator.
-- A reciprocal can overflow for a subnormal divisor. Retry the original
-- quotient rule in input order on any nonfinite aggregate.
sumQuotientDerivatives :: (Dual -> (Dual,Dual)) -> (Int -> Double) -> Int -> Double
sumQuotientDerivatives f input n =
  let trial x = case f x of
        (Dual a u,Dual b v) ->
          let r = 1/b
          in Dual (a*r) ((u-a*r*v)*r)
      exact x = case f x of
        (p,q) -> p/q
      s = sumDerivativesFast trial input n
  in if isNaN s || isInfinite s then sumDerivatives exact input n else s

-- One seed per input. Rows are output components, columns are inputs.
gradient :: ([Dual] -> Dual) -> [Double] -> [Double]
gradient f xs =
  let one i = case f (zipWith (\x j -> Dual x (if i == j then 1 else 0)) xs [0..length xs-1]) of
        Dual _ d -> d
  in map one [0..length xs-1]

jacobian :: ([Dual] -> [Dual]) -> [Double] -> Maybe [[Double]]
jacobian f xs =
  let n = length xs
      one i = map (\(Dual _ d) -> d) (f (zipWith (\x j -> Dual x (if i == j then 1 else 0)) xs [0..n-1]))
      cols = map (V.fromList . one) [0..n-1]
      m = if n == 0 then length (f []) else V.length (head cols)
  in if all (\col -> V.length col == m) cols
     then Just (map (\i -> map (\col -> col V.! i) cols) [0..m-1])
     else Nothing
