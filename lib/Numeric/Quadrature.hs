-- Finite-interval rules. Absolute error estimates assume a resolved,
-- reasonably smooth integrand. Split at known discontinuities beforehand.
module Numeric.Quadrature (gauss8, integrate, estimate) where

import FastPrelude
import Numeric.Stable

-- Eight-point Gauss-Legendre, no allocation or tolerance test. Signed bounds.
gauss8 :: (Double -> Double) -> Double -> Double -> Double
gauss8 f a b =
  let c = 0.5*a+0.5*b
      h = 0.5*b-0.5*a
      pair t = f (c-h*t) + f (c+h*t)
      x = 0.362683783378361983*pair 0.183434642495649805
      y = 0.313706645877887287*pair 0.525532409916328986
      z = 0.222381034453374471*pair 0.796666477413626740
      w = 0.101228536290376259*pair 0.960289856497536232
  in h*((x+y)+(z+w))

-- Embedded 7/15 Gauss-Kronrod pair. Reuse all Gauss samples. Track
-- the weighted absolute integral separately for the roundoff floor.
panel :: (Double -> Double) -> Double -> Double -> (Double,Double)
panel f a b =
  let h = (b-a)*0.5
      c = a+h
      pair t w =
        let l = f (c-h*t)
            r = f (c+h*t)
        in (w*l+w*r,w*abs l+w*abs r)
      m = f c
      (s1,u1) = pair 0.207784955007898468 0.204432940075298892
      (s2,u2) = pair 0.405845151377397167 0.190350578064785410
      (s3,u3) = pair 0.586087235467691130 0.169004726639267903
      (s4,u4) = pair 0.741531185599394440 0.140653259715525919
      (s5,u5) = pair 0.864864423359769073 0.104790010322250184
      (s6,u6) = pair 0.949107912342758525 0.063092092629978553
      (s7,u7) = pair 0.991455371120812639 0.022935322010529225
      s0 = 0.209482141084727828*m
      g = 0.417959183673469388*m +
          (0.381830050505118945/0.190350578064785410)*s2 +
          (0.279705391489276668/0.140653259715525919)*s4 +
          (0.129484966168869693/0.063092092629978553)*s6
      k = (s0+s1)+(s2+s3)+(s4+s5)+(s6+s7)
      mag = abs s0+u1+u2+u3+u4+u5+u6+u7
      err = abs (k-g)+1.1102230246251565e-14*mag
  in (h*k,h*err)

-- Absolute tolerance and a hard limit on total panels, including rejects.
-- Local error budgets add up to the original tolerance. The work list
-- avoids deep non-tail recursion for endpoint singularities.
estimate :: (Double -> Double) -> Double -> Double -> Double -> Int -> Maybe (Double,Double,Int)
estimate f a b tol limit =
  let go [] total err count =
        if finite total && finite err && err <= tol then Just (if b<a then negate total else total,err,count)
        else Nothing
      go ((l,r,budget):rest) total err count =
        if count >= limit then Nothing
        else let mid = l+(r-l)*0.5
                 (v,e) = panel f l r
             in if not (finite v && finite e) || mid <= l || mid >= r then Nothing
                else if e <= budget then go rest (total+v) (err+e) (count+1)
                else go ((l,mid,budget*0.5):(mid,r,budget*0.5):rest) total err (count+1)
  in if not (finite a && finite b && finite (b-a) && finite tol) || tol <= 0 || limit < 1
     then Nothing
     else if a == b then Just (0,0,0)
     else go [(min a b,max a b,tol)] 0 0 0

integrate :: (Double -> Double) -> Double -> Double -> Double -> Int -> Maybe Double
integrate f a b tol limit = fmap (\(v,_,_) -> v) (estimate f a b tol limit)
