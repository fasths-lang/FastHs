-- Immutable views. RGBA counts pixels and PCM16 counts individual samples.
-- The checked byte count is never computed by wrapping a machine product.
module Data.Media.Sized
  ( RGBA, PCM16, rgba, pcm16, pixels, samples, rgbaBytes, pcmBytes, over, mix ) where

import FastPrelude
import Data.Sized (Size, sizeInt, toSize)
import qualified Data.Media as M

newtype RGBA (pixels :: Nat) = Pixels Str
newtype PCM16 (samples :: Nat) = Samples Str

matches :: Int -> Size -> Str -> Bool
matches stride n bytes =
  rem (strLen bytes) stride == 0 && quot (strLen bytes) stride == sizeInt n

rgba :: foreach (pixels :: Size) -> Str -> Maybe (RGBA pixels)
rgba n s = if matches 4 n s then Just (Pixels s) else Nothing

pcm16 :: foreach (samples :: Size) -> Str -> Maybe (PCM16 samples)
pcm16 n s = if matches 2 n s then Just (Samples s) else Nothing

countUnits :: Int -> Str -> Size
countUnits stride s = case toSize (quot (strLen s) stride) of
  Just n -> n
  Nothing -> error "invalid media size"

pixels :: RGBA n -> Size
pixels (Pixels s) = countUnits 4 s

samples :: PCM16 n -> Size
samples (Samples s) = countUnits 2 s

rgbaBytes :: RGBA n -> Str
rgbaBytes (Pixels s) = s

pcmBytes :: PCM16 n -> Str
pcmBytes (Samples s) = s

-- Both inputs must already contain premultiplied pixels.
over :: RGBA n -> RGBA n -> Maybe (RGBA n)
over (Pixels a) (Pixels b) =
  case M.overRGBA a b of
    Just out -> Just (Pixels out)
    Nothing -> Nothing

mix :: PCM16 n -> PCM16 n -> Maybe (PCM16 n)
mix (Samples a) (Samples b) =
  case M.mixPCM16 a b of
    Just out -> Just (Samples out)
    Nothing -> Nothing
