-- Streaming real digital filters with an explicit delay state.
module Numeric.Filter (Filter, design, run, fir, lowpass, highpass, response) where
import FastPrelude
import Numeric.Stable (finite)
import Data.Complex (Complex((:+)), cis, magnitude)

data Filter = Filter [Double] [Double] [Double]

-- Denominator includes a0. Normalize and pad coefficients once.
design :: [Double] -> [Double] -> Maybe Filter
design [] _ = Nothing
design _ [] = Nothing
design num den@(a:_) =
  let n = max (length num) (length den)
      coeff xs = map (/a) xs ++ replicate (n-length xs) 0
  in if a == 0 || not (finite a) then Nothing
     else let b = coeff num
              d = coeff den
          in if all finite b && all finite d then Just (Filter b d (replicate (n-1) 0)) else Nothing

-- Transposed direct form II. Carry the returned Filter to the next block.
run :: Filter -> [Double] -> Maybe ([Double],Filter)
run (Filter b a state) samples =
  let go [] s acc = Just (reverse acc,Filter b a s)
      go (x:xs) s acc =
        let y = x*head b+(if null s then 0 else head s)
            next = zipWith3 (\u v z -> u*x-v*y+z) (tail b) (tail a) (drop 1 s ++ [0])
        in if finite y && all finite next then go xs next (y:acc) else Nothing
  in go samples state []

fir :: [Double] -> [Double] -> Maybe [Double]
fir b xs = case design b [1] of
             Nothing -> Nothing
             Just f -> fmap fst (run f xs)

-- Second-order Butterworth sections. Cutoff measured in cycles/sample.
butter :: Bool -> Double -> Maybe Filter
butter high f =
  if not (finite f) || f <= 0 || f >= 0.5 then Nothing
  else let k = tan (pi*f)
           x = k*k
           t = sqrt 2*k
           b = if high then [1,-2,1] else [x,2*x,x]
       in design b [1+t+x,2*(x-1),1-t+x]

lowpass :: Double -> Maybe Filter
lowpass = butter False
highpass :: Double -> Maybe Filter
highpass = butter True

response :: Filter -> Double -> Maybe (Complex Double)
response (Filter b a _) f =
  let z = cis (-2*pi*f)
      poly xs = foldl (\v x -> v*z+(x :+ 0)) (0 :+ 0) (reverse xs)
      d = poly a
  in if not (finite f) || magnitude d == 0 then Nothing
     else let h = poly b/d in if finite (magnitude h) then Just h else Nothing
