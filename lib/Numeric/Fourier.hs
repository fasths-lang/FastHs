-- FFT of arbitrary positive length by Bluestein convolution. Rows
-- and columns are transformed independently for rectangular spectra.
module Numeric.Fourier (fft, ifft, fft2, ifft2, convolve, stft, powerSpectrum) where
import FastPrelude
import Data.Complex (Complex((:+)), cis, realPart, conjugate)
import Data.List (transpose)
import qualified Data.Vector as V
import qualified Numeric.Signal as R

type C = Complex Double

size :: Int -> Int
size n =
  let go k = if k >= n then k else go (k*2)
  in go 1

pad :: Int -> [C] -> [C]
pad n xs = xs ++ replicate (n-length xs) (0 :+ 0)

circular :: [C] -> [C] -> Maybe [C]
circular a b = do
  u <- R.fft a
  v <- R.fft b
  R.ifft (zipWith (*) u v)

fft :: [C] -> Maybe [C]
fft xs =
  let n = length xs
  in if n == 0 || n > 2147483647 then Nothing
     else if andI n (n-1) == 0 then R.fft xs
     else let m = size (2*n-1)
              phase k = cis (pi*fromIntegral (rem (k*k) (2*n))/fromIntegral n)
              c = map phase [0..n-1]
              d = map conjugate c
              b = pad (m-n+1) c ++ reverse (tail c)
          in fmap (zipWith (*) d) (circular (pad m (zipWith (*) xs d)) b)

ifft :: [C] -> Maybe [C]
ifft xs =
  let n = length xs
      scale (x :+ y) = (x/fromIntegral n) :+ (negate y/fromIntegral n)
  in if andI n (n-1) == 0 then R.ifft xs else fmap (map scale) (fft (map conjugate xs))

transform2 :: ([C] -> Maybe [C]) -> [[C]] -> Maybe [[C]]
transform2 _ [] = Nothing
transform2 f rows@(r:_) =
  if null r || any (\x -> length x /= length r) rows then Nothing
  else do
    a <- mapM f rows
    b <- mapM f (transpose a)
    return (transpose b)

fft2 :: [[C]] -> Maybe [[C]]
fft2 = transform2 fft
ifft2 :: [[C]] -> Maybe [[C]]
ifft2 = transform2 ifft

convolve :: [Double] -> [Double] -> [Double]
convolve [] _ = []
convolve _ [] = []
convolve a b =
  let n = length a+length b-1
      m = size n
      input xs = pad m (map (:+ 0) xs)
  in case circular (input a) (input b) of
       Nothing -> panic "invalid FFT extent"
       Just z -> map realPart (take n z)

-- One row per complete window. No implicit padding or centering.
stft :: [Double] -> Int -> [Double] -> Maybe [[C]]
stft window hop samples =
  let n = length window
      a = V.fromList samples
      segment i = fft (zipWith (\w x -> (w*x) :+ 0) window (V.toList (V.slice i n a)))
      go i acc =
        if i > V.length a-n then Just (reverse acc)
        else case segment i of
          Nothing -> Nothing
          Just z -> if hop > V.length a-n-i then Just (reverse (z:acc)) else go (i+hop) (z:acc)
  in if hop <= 0 || n == 0 then Nothing else go 0 []

-- Single-sided periodic power, DC and Nyquist counted only once.
powerSpectrum :: [Double] -> Maybe [Double]
powerSpectrum xs =
  let n = length xs
      p i (x :+ y) =
        let a = x/fromIntegral n
            b = y/fromIntegral n
        in (a*a+b*b)*(if i == 0 || 2*i == n then 1 else 2)
  in fmap (zipWith p [0..quot n 2]) (fft (map (:+ 0) xs))
