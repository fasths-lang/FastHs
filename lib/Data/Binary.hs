-- Raw byte records over Str. Reads borrow the original region. Only
-- encode and encodeRecords allocate payload, in one exact-size buffer.
module Data.Binary
  ( Writer, encode, encodeRecords, recordCount, recordAt, getBytes
  , encodeFrame, decodeFrame, validRange
  , getWord8, getWord16LE, getWord16BE, getWord32LE, getWord32BE
  , getWord64LE, getWord64BE, getWord128LE, getWord128BE
  , putBytes, putWord8, putWord16LE, putWord16BE, putWord32LE, putWord32BE
  , putWord64LE, putWord64BE, putWord128LE, putWord128BE
  ) where

import Data.Word
import Data.Wide (word128, word128Words)

loadWord :: Str -> Int -> Int -> Int
loadWord = _primitive "fast.binaryRead"

storeWord :: Str -> Int -> Int -> Int -> Str
storeWord = _primitive "fast.binaryWrite"

-- A nested encoder can capture its caller's cursor. Never publish the
-- wrong buffer, even if their byte counts happen to match.
sameBuffer :: Str -> Str -> Bool
sameBuffer = _primitive "fast.binarySame"

validRange :: Int -> Int -> Int -> Bool
validRange size off n = off >= 0 && n >= 0 && off <= size && n <= size - off

fits :: Str -> Int -> Int -> Bool
fits s = validRange (strLen s)

getBytes :: Str -> Int -> Int -> Maybe Str
getBytes s off n = if fits s off n then Just (strSlice s off n) else Nothing

-- Reject a trailing partial record. Check index before multiplying.
recordCount :: Int -> Str -> Maybe Int
recordCount width s =
  if width <= 0 || rem (strLen s) width /= 0 then Nothing
  else Just (quot (strLen s) width)

recordAt :: Int -> Int -> Str -> Maybe Str
recordAt width i s =
  case recordCount width s of
    Just n | i >= 0 && i < n -> Just (strSlice s (i*width) width)
    _ -> Nothing

getWord8 :: Str -> Int -> Maybe Word8
getWord8 s off = if fits s off 1 then Just (fromIntegral (loadWord s off 1)) else Nothing

getWord16LE :: Str -> Int -> Maybe Word16
getWord16LE s off = if fits s off 2 then Just (fromIntegral (loadWord s off 2)) else Nothing

getWord16BE :: Str -> Int -> Maybe Word16
getWord16BE s off = if fits s off 2 then Just (fromIntegral (loadWord s off (-2))) else Nothing

getWord32LE :: Str -> Int -> Maybe Word32
getWord32LE s off = if fits s off 4 then Just (fromIntegral (loadWord s off 4)) else Nothing

getWord32BE :: Str -> Int -> Maybe Word32
getWord32BE s off = if fits s off 4 then Just (fromIntegral (loadWord s off (-4))) else Nothing

getWord64LE :: Str -> Int -> Maybe Word64
getWord64LE s off = if fits s off 8 then Just (fromIntegral (loadWord s off 8)) else Nothing

getWord64BE :: Str -> Int -> Maybe Word64
getWord64BE s off = if fits s off 8 then Just (fromIntegral (loadWord s off (-8))) else Nothing

getWord128LE :: Str -> Int -> Maybe Word128
getWord128LE s off =
  if fits s off 16 then Just (word128 (loadWord s (off+8) 8) (loadWord s off 8))
  else Nothing

getWord128BE :: Str -> Int -> Maybe Word128
getWord128BE s off =
  if fits s off 16 then Just (word128 (loadWord s off (-8)) (loadWord s (off+8) (-8)))
  else Nothing

-- A writer is a forward-only cursor for the current record.
data Writer = Cursor Str Int Int

encode :: Int -> (Writer -> Writer) -> Str
encode width f = encodeRecords width 1 (\_ -> f)

encodeRecords :: Int -> Int -> (Int -> Writer -> Writer) -> Str
encodeRecords width count fill
  | width <= 0 || count < 0 || count > quot maxBound width = panic "invalid binary record size"
  | otherwise =
      let go i off buf =
            if i == count then buf else
              let end = off + width
              in case fill i (Cursor buf off end) of
                Cursor next pos limit ->
                  if pos /= end || limit /= end then panic "incomplete binary record"
                  else if not (sameBuffer buf next) then panic "wrong binary writer"
                  else go (i+1) end next
      in go 0 0 (primStrAlloc (width * count))

putBytes :: Str -> Writer -> Writer
putBytes src (Cursor buf off end) =
  let n = strLen src
  in if n > end - off then panic "binary record overflow"
     else Cursor (primStrCopy buf off src) (off+n) end

putField :: Int -> Int -> Writer -> Writer
putField code value (Cursor buf off end) =
  let n = abs code
  in if n > end - off then panic "binary record overflow"
     else Cursor (storeWord buf off code value) (off+n) end

putWord8 :: Word8 -> Writer -> Writer
putWord8 x = putField 1 (fromIntegral x)

putWord16LE :: Word16 -> Writer -> Writer
putWord16LE x = putField 2 (fromIntegral x)

putWord16BE :: Word16 -> Writer -> Writer
putWord16BE x = putField (-2) (fromIntegral x)

putWord32LE :: Word32 -> Writer -> Writer
putWord32LE x = putField 4 (fromIntegral x)

putWord32BE :: Word32 -> Writer -> Writer
putWord32BE x = putField (-4) (fromIntegral x)

putWord64LE :: Word64 -> Writer -> Writer
putWord64LE x = putField 8 (fromIntegral x)

putWord64BE :: Word64 -> Writer -> Writer
putWord64BE x = putField (-8) (fromIntegral x)

putWord128LE :: Word128 -> Writer -> Writer
putWord128LE x w =
  let (h,l) = word128Words x
  in putField 8 h (putField 8 l w)

putWord128BE :: Word128 -> Writer -> Writer
putWord128BE x w =
  let (h,l) = word128Words x
  in putField (-8) l (putField (-8) h w)

-- One complete frame, big endian (magic, version, payload bytes).
encodeFrame :: Word32 -> Word16 -> Str -> Maybe Str
encodeFrame magic version payload =
  let n = strLen payload
  in if n > 4294967295 then Nothing else
       Just (encode (10+n) (\w -> putBytes payload (putWord32BE (fromIntegral n)
             (putWord16BE version (putWord32BE magic w)))))

decodeFrame :: Word32 -> Word16 -> Str -> Maybe Str
decodeFrame magic version s =
  case (getWord32BE s 0, getWord16BE s 4, getWord32BE s 6) of
    (Just m, Just v, Just n) | m == magic && v == version && fromIntegral n == strLen s - 10 ->
      getBytes s 10 (fromIntegral n)
    _ -> Nothing
