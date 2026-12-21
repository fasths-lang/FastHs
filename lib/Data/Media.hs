-- Stateless byte views. Raw media inputs are always validated before
-- entering the native kernel, including when the left input is empty.
module Data.Media (premultiplyRGBA, overRGBA, overStraightRGBA, mixPCM16, affineXYZ) where

import FastPrelude

mediaBytes :: Int -> Str -> Str -> Str
mediaBytes = _primitive "fast.mediaKernel"

premultiplyRGBA :: Str -> Maybe Str
premultiplyRGBA a =
  if rem (strLen a) 4 == 0 then Just (mediaBytes 0 a "") else Nothing

overRGBA :: Str -> Str -> Maybe Str
overRGBA src dst =
  if strLen src == strLen dst && rem (strLen src) 4 == 0
  then Just (mediaBytes 3 src dst) else Nothing

-- Straight RGBA8 source over a premultiplied destination. The result is
-- premultiplied, with the same rounding as premultiplyRGBA then overRGBA.
overStraightRGBA :: Str -> Str -> Maybe Str
overStraightRGBA src dst =
  if strLen src == strLen dst && rem (strLen src) 4 == 0
  then Just (mediaBytes 5 src dst) else Nothing

mixPCM16 :: Str -> Str -> Maybe Str
mixPCM16 a b =
  if strLen a == strLen b && rem (strLen a) 2 == 0
  then Just (mediaBytes 1 a b) else Nothing

-- Little-endian binary64, three planes and a row-major 3x4 transform.
affineXYZ :: Str -> Str -> Maybe Str
affineXYZ xyz matrix =
  if rem (strLen xyz) 24 == 0 && strLen matrix == 96
  then Just (mediaBytes 2 xyz matrix) else Nothing
