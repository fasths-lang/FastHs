-- Dormand-Prince explicit 5(4) pair, finite nonstiff IVPs. Tolerances
-- bound the componentwise embedded estimate, not global error. The step
-- budget counts rejections as well as accepted steps.
module Numeric.ODE (rk45) where
import FastPrelude
import Numeric.Stable (finite)

rk45 :: (Double -> [Double] -> [Double]) -> Double -> Double -> [Double]
     -> Double -> Double -> Int -> Maybe [Double]
rk45 f a b y0 atol rtol limit =
  let n = length y0
      valid y = length y == n && all finite y
      rhs t x =
        if not (finite t && valid x) then Nothing
        else let y = f t x in if valid y then Just y else Nothing
      attempt t y k1 dt left =
        let lastStep = abs dt >= abs (b-t)
            h = if lastStep then b-t else dt
            u = if lastStep then b else t+h
            inc x (c,k) = zipWith (\v z -> v+(h*c)*z) x k
            stage s terms = rhs (t+h*s) (foldl inc y terms)
            scale x z d = abs d/(atol+rtol*max (abs x) (abs z))
        in if left <= 0 || u == t then Nothing else do
          k2 <- stage (1/5) [(1/5,k1)]
          k3 <- stage (3/10) [(3/40,k1),(9/40,k2)]
          k4 <- stage (4/5) [(44/45,k1),(-56/15,k2),(32/9,k3)]
          k5 <- stage (8/9) [(19372/6561,k1),(-25360/2187,k2),(64448/6561,k3),(-212/729,k4)]
          k6 <- rhs u (foldl inc y [(9017/3168,k1),(-355/33,k2),(46732/5247,k3),
                                   (49/176,k4),(-5103/18656,k5)])
          let next = foldl inc y [(35/384,k1),(500/1113,k3),(125/192,k4),(-2187/6784,k5),(11/84,k6)]
          k7 <- rhs u next
          let delta = foldl inc (replicate n 0) [(-71/57600,k1),(71/16695,k3),(-71/1920,k4),
                                                 (17253/339200,k5),(-22/525,k6),(1/40,k7)]
              ratios = zipWith3 scale y next delta
              e = maximum ratios
              factor = if e == 0 then 5 else min 5 (max 0.2 (0.9*exp (-0.2*log e)))
          if not (all finite ratios) then Nothing
          else Just (u,next,k7,e,factor*h)
      -- Keep the stage continuations outside the recursive group so that
      -- each accepted or rejected step is a direct tail call even at -O0.
      step t y k1 dt left =
        case attempt t y k1 dt left of
          Nothing -> Nothing
          Just (u,next,k7,e,h) ->
            if e > 1 then step t y k1 h (left-1)
            else if u == b then Just next
            else step u next k7 h (left-1)
  in if n == 0 || limit < 0 || atol <= 0 || rtol < 0 ||
        not (all finite [a,b,b-a,atol,rtol] && valid y0) then Nothing
     else if a == b then Just y0
     else case rhs a y0 of
       Nothing -> Nothing
       Just k -> step a y0 k (b-a) limit
