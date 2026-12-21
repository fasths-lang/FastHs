-- Interleaved signed 16-bit PCM. A frame has one sample per channel.
module Audio.Signal
  ( PCM, rate, channels, frames, bytes, fromBytes, generate, sample, mix
  , gain, tone, resampleLinear, slice, rms, lowpass, toMono ) where

import FastPrelude
import qualified Data.Media as N
import Numeric.Stable (finite)

data PCM = PCM Int Int Str

rate :: PCM -> Int
rate (PCM r _ _) = r
channels :: PCM -> Int
channels (PCM _ c _) = c
frames :: PCM -> Int
frames (PCM _ c b) = quot (strLen b) (2*c)
bytes :: PCM -> Str
bytes (PCM _ _ b) = b

valid :: Int -> Int -> Bool
valid r c = (c == 1 || c == 2) && r > 0 && r <= quot 4294967295 (2*c)

fromBytes :: Int -> Int -> Str -> Maybe PCM
fromBytes r c b =
  if valid r c && rem (strLen b) (2*c) == 0 then Just (PCM r c b) else Nothing

read16 :: Str -> Int -> Int -> Int
read16 = _primitive "fast.binaryRead"
put :: Str -> Int -> Int -> Int -> Str
put = _primitive "fast.binaryWrite"

clamp :: Int -> Int
clamp x = max (-32768) (min 32767 x)

quantize :: Double -> Int
quantize x = round (max (-32768) (min 32767 x))

generate :: Int -> Int -> Int -> (Int -> Int -> Int) -> Maybe PCM
generate r c n f =
  let go i b =
        if i == n*c then PCM r c b
        else go (i+1) (put b (2*i) 2 (clamp (f (quot i c) (rem i c))))
  in if not (valid r c) || n < 0 || n > quot (quot maxBound 2) c then Nothing
     else Just (go 0 (primStrAlloc (2*n*c)))

sample :: PCM -> Int -> Int -> Int
sample p i j =
  let c = channels p
  in if i < 0 || i >= frames p || j < 0 || j >= c then panic "PCM sample index"
     else let u = read16 (bytes p) (2*(i*c+j)) 2 in if u < 32768 then u else u-65536

-- Preserve mono storage. For stereo the sum is exact, even at both rails.
toMono :: PCM -> Maybe PCM
toMono p =
  if channels p == 1 then Just p
  else generate (rate p) 1 (frames p)
         (\i _ -> quantize (fromIntegral (sample p i 0 + sample p i 1) * 0.5))

mix :: PCM -> PCM -> Maybe PCM
mix (PCM r c a) (PCM s d b) =
  if r /= s || c /= d then Nothing else fmap (PCM r c) (N.mixPCM16 a b)

gain :: Double -> PCM -> Maybe PCM
gain g p =
  if not (finite g) then Nothing
  else generate (rate p) (channels p) (frames p) (\i j -> quantize (g*fromIntegral (sample p i j)))

tone :: Int -> Double -> Double -> Int -> Maybe PCM
tone r hz amplitude n =
  if not (finite hz && finite amplitude) || hz < 0 || 2*hz > fromIntegral r ||
     abs amplitude > 1 then Nothing
  else generate r 1 n (\i _ -> quantize (32767*amplitude*sin (2*pi*hz*fromIntegral i/fromIntegral r)))

slice :: Int -> Int -> PCM -> Maybe PCM
slice off n p =
  let k = 2*channels p
  in if off < 0 || n < 0 || off > frames p-n then Nothing
     else Just (PCM (rate p) (channels p) (strSlice (bytes p) (off*k) (n*k)))

-- Linear interpolation with endpoint hold. Does not low-pass before
-- decimation. Apply a suitable anti-aliasing filter before downsampling.
resampleLinear :: Int -> PCM -> Maybe PCM
resampleLinear r p =
  let n = frames p
      s = rate p
      at i j =
        let k = quot (i*s) r
            a = fromIntegral (sample p k j)
            b = fromIntegral (sample p (min (k+1) (n-1)) j)
        in quantize (a+(b-a)*fromIntegral (rem (i*s) r)/fromIntegral r)
  in if not (valid r (channels p)) || n > quot maxBound r then Nothing
     else generate r (channels p) (quot (n*r) s) at

rms :: PCM -> Double
rms p =
  let n = frames p*channels p
      go i a = if i == n then sqrt (a/fromIntegral n)
               else let x = fromIntegral (sample p (quot i (channels p)) (rem i (channels p)))/32768
                    in go (i+1) (a+x*x)
  in if n == 0 then 0 else go 0 0

-- First-order RC low-pass, independent zero initial state per channel.
lowpass :: Double -> PCM -> Maybe PCM
lowpass hz p =
  let c = channels p
      a = 1-exp (-2*pi*hz/fromIntegral (rate p))
      go i u v buf =
        if i == frames p then PCM (rate p) c buf
        else let step j x = x+a*(fromIntegral (sample p i j)-x)
                 x = step 0 u
                 b = put buf (2*i*c) 2 (quantize x)
             in if c == 1 then go (i+1) x v b
                else let y = step 1 v in go (i+1) x y (put b (4*i+2) 2 (quantize y))
  in if hz <= 0 || 2*hz > fromIntegral (rate p) || not (finite hz) then Nothing
     else Just (go 0 0 0 (primStrAlloc (strLen (bytes p))))
