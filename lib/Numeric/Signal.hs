-- Radix-two complex transforms. Outputs are in ordinary frequency order.
module Numeric.Signal (fft, ifft, convolve, hann) where

import FastPrelude
import Data.Complex (Complex((:+)), cis)

type C = Complex Double

transform :: Bool -> [C] -> Maybe [C]
transform inverse xs =
  let n = length xs
      sign = if inverse then 2.0 else -2.0
      rev k i r = if k == 1 then r else rev (quot k 2) (quot i 2) (2*r+rem i 2)
      fill _ [] buf = buf
      fill i (y:ys) buf = fill (i+1) ys (primListPoke buf (rev n i 0) y)
      stage width buf =
        let half = quot width 2
            -- Reuse each twiddle across all groups of a stage.
            column j acc =
              if j == half then acc
              else let angle = sign*pi*fromIntegral j/fromIntegral width
                       twiddle = cis angle :: C
                       groups i b =
                         if i >= n then b
                         else let u = primPackedAt b i
                                  v = twiddle * primPackedAt b (i+half)
                                  left = primListPoke b i (u+v)
                              in groups (i+width) (primListPoke left (i+half) (u-v))
                   in column (j+1) (groups j acc)
            next = column 0 buf
        in if width == n then next else stage (width*2) next
  in if n == 0 || andI n (n-1) /= 0 then Nothing
     else if n == 1 then Just xs
     else let ys = stage 2 (fill 0 xs (primListAlloc n))
              scale (a :+ b) = (a/fromIntegral n) :+ (b/fromIntegral n)
          in Just (if inverse then map scale ys else ys)

fft :: [C] -> Maybe [C]
fft = transform False

ifft :: [C] -> Maybe [C]
ifft = transform True

-- Direct full linear convolution, including partial end overlaps.
convolve :: [Double] -> [Double] -> [Double]
convolve [] _ = []
convolve _ [] = []
convolve xs ys =
  let n = length xs + length ys - 1
      zero i buf = if i == n then buf else zero (i+1) (primListPoke buf i 0.0)
      outer _ [] buf = buf
      outer k (x:rest) buf =
        let inner _ [] b = b
            inner j (y:more) b = inner (j+1) more (primListPoke b j (primPackedAt b j+x*y))
        in outer (k+1) rest (inner k ys buf)
  in outer 0 xs (zero 0 (primListAlloc n))

hann :: Int -> [Double]
hann n =
  if n <= 0 then [] else if n == 1 then [1.0]
  else map (\i -> 0.5-0.5*cos (2*pi*fromIntegral i/fromIntegral (n-1))) [0..n-1]
