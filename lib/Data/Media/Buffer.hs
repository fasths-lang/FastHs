-- Fixed, region-owned byte storage. Neither a mutable view nor its
-- constructor can be extracted as a Str. Use freeze for a stable copy.
module Data.Media.Buffer
  ( Buffer, Source(..), new, withBuffer, size, load, clear, freeze, readByte
  , foldBytes, writeTo, premultiply, over, overStraight, mixPCM16, affineXYZ ) where

import FastPrelude

data Buffer = Buffer Str
data Source = Bytes Str | Current Buffer

mediaInto :: Int -> Str -> Str -> Str -> World -> Int
mediaInto = _primitive "fast.mediaInto"

size :: Buffer -> Int
size (Buffer buf) = strLen buf

view :: Source -> Str
view (Bytes s) = s
view (Current (Buffer s)) = s

new :: Int -> IO Buffer
new n =
  if n < 0 || n > maxBound-63 then panic "media buffer size out of range"
  else if n == 0 then return (Buffer "")
  else IO (\w -> let raw = primStrAlloc (n+63)
                     off = mediaInto 4 raw "" "" w
                 in Buffer (strSlice raw off n))

-- The budget includes alignment padding and the callback's scratch space.
withBuffer :: Int -> Int -> (Buffer -> IO a) -> IO a
withBuffer budget n action = withRegion budget (new n >>= action)

clear :: Buffer -> IO ()
clear (Buffer dst) = IO (\w -> let _ = mediaInto 4 dst "" "" w in ())

load :: Buffer -> Str -> IO Bool
load (Buffer dst) src =
  IO (\_ -> if strLen src /= strLen dst then False
            else let _ = primStrCopy dst 0 src in True)

freeze :: Buffer -> IO Str
freeze (Buffer src) = IO (\_ -> primStrCopy (primStrAlloc (strLen src)) 0 src)

readByte :: Buffer -> Int -> IO Int
readByte (Buffer src) i = IO (\_ -> ord (strAt src i))

foldBytes :: (Int -> Int -> Int -> Int) -> Int -> Buffer -> IO Int
foldBytes f initial (Buffer src) =
  IO (\_ -> let go i s = if i == strLen src then s
                         else go (i+1) (f s i (ord (strAt src i)))
            in go 0 initial)

-- Synchronous, no snapshot or per-frame byte allocation.
writeTo :: Int -> Buffer -> IO ()
writeTo fd (Buffer src) = hPutStr fd src

premultiply :: Buffer -> Source -> IO Bool
premultiply (Buffer dst) src = IO (\w -> mediaInto 0 dst (view src) "" w == 1)

-- Both inputs and output are premultiplied RGBA8.
over :: Buffer -> Source -> Source -> IO Bool
over (Buffer dst) a b = IO (\w -> mediaInto 3 dst (view a) (view b) w == 1)

-- Straight source over a premultiplied background, with no temporary image.
-- Either input may be the output buffer.
overStraight :: Buffer -> Source -> Source -> IO Bool
overStraight (Buffer dst) a b = IO (\w -> mediaInto 5 dst (view a) (view b) w == 1)

mixPCM16 :: Buffer -> Source -> Source -> IO Bool
mixPCM16 (Buffer dst) a b = IO (\w -> mediaInto 1 dst (view a) (view b) w == 1)

-- Three contiguous binary64 planes. The matrix is a 3x4 byte view.
affineXYZ :: Buffer -> Source -> Str -> IO Bool
affineXYZ (Buffer dst) xyz matrix = IO (\w -> mediaInto 2 dst (view xyz) matrix w == 1)
