module Data.Complex
  ( Complex((:+))
  , realPart
  , imagPart
  , mkPolar
  , cis
  , polar
  , magnitude
  , phase
  , conjugate
  ) where

import FastPrelude

infix 6 :+

data Complex a = !a :+ !a
  deriving (Eq, Show, Read)

realPart :: Complex a -> a
realPart (x :+ _) = x

imagPart :: Complex a -> a
imagPart (_ :+ y) = y

conjugate :: Num a => Complex a -> Complex a
conjugate (x :+ y) = x :+ negate y

mkPolar :: Floating a => a -> a -> Complex a
mkPolar r theta = (r * cos theta) :+ (r * sin theta)

cis :: Floating a => a -> Complex a
cis theta = cos theta :+ sin theta

polar :: RealFloat a => Complex a -> (a, a)
polar z = (magnitude z, phase z)

magnitude :: RealFloat a => Complex a -> a
magnitude (x :+ y) =
  let k = max (exponent x) (exponent y)
      sx = scaleFloat (negate k) x
      sy = scaleFloat (negate k) y
  in scaleFloat k (sqrt (sx * sx + sy * sy))

phase :: RealFloat a => Complex a -> a
phase (0 :+ 0) = 0
phase (x :+ y) = atan2 y x

instance Functor Complex where
  fmap f (x :+ y) = f x :+ f y

instance Foldable Complex where
  foldr f z (x :+ y) = f x (f y z)

instance Traversable Complex where
  traverse f (x :+ y) = (:+) <$> f x <*> f y

instance RealFloat a => Num (Complex a) where
  (x :+ y) + (x' :+ y') = (x + x') :+ (y + y')
  (x :+ y) - (x' :+ y') = (x - x') :+ (y - y')
  (x :+ y) * (x' :+ y') = (x * x' - y * y') :+ (x * y' + y * x')
  negate (x :+ y)       = negate x :+ negate y
  abs z                 = magnitude z :+ 0
  signum (0 :+ 0)       = 0 :+ 0
  signum z@(x :+ y)     = let r = magnitude z in (x / r) :+ (y / r)
  fromInteger n         = fromInteger n :+ 0

instance RealFloat a => Fractional (Complex a) where
  (x :+ y) / (x' :+ y') =
    let k = max (exponent x') (exponent y')
        x'' = scaleFloat (negate k) x'
        y'' = scaleFloat (negate k) y'
        d   = x' * x'' + y' * y''
    in ((x * x'' + y * y'') / d) :+ ((y * x'' - x * y'') / d)
  fromRational a = fromRational a :+ 0

instance RealFloat a => Floating (Complex a) where
  pi = pi :+ 0
  exp (x :+ y) = let expx = exp x in (expx * cos y) :+ (expx * sin y)
  log z = log (magnitude z) :+ phase z
  sqrt (0 :+ 0) = 0 :+ 0
  sqrt z@(x :+ y) =
    let u = sqrt ((magnitude z + abs x) / 2)
        v = abs y / (2 * u)
    in if x >= 0 then u :+ (if y < 0 then negate v else v)
       else v :+ (if y < 0 then negate u else u)
  sin (x :+ y) = (sin x * cosh y) :+ (cos x * sinh y)
  cos (x :+ y) = (cos x * cosh y) :+ (negate (sin x * sinh y))
  tan (x :+ y) =
    let sx = sin x; cx = cos x; sy = sinh y; cy = cosh y
        d  = cx * cx + sy * sy
    in ((sx * cx) / d) :+ ((sy * cy) / d)
  sinh (x :+ y) = (sinh x * cos y) :+ (cosh x * sin y)
  cosh (x :+ y) = (cosh x * cos y) :+ (sinh x * sin y)
  tanh (x :+ y) =
    let sx = sinh x; cx = cosh x; sy = sin y; cy = cos y
        d  = sx * sx + cy * cy
    in ((sx * cx) / d) :+ ((sy * cy) / d)
  asin z@(x :+ y) =
    let (u :+ v) = log ((negate y :+ x) + sqrt (1 - z * z))
    in v :+ negate u
  acos z =
    let (u :+ v) = log (z + (0 :+ 1) * sqrt (1 - z * z))
    in v :+ negate u
  atan z@(x :+ y) =
    let (u :+ v) = log (((1 - y) :+ x) / sqrt (1 + z * z))
    in v :+ negate u
  asinh z = log (z + sqrt (1 + z * z))
  acosh z = log (z + sqrt (z + 1) * sqrt (z - 1))
  atanh z = 0.5 * log ((1 + z) / (1 - z))
