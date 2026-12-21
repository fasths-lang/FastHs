module Data.UUID
  ( UUID(..)
  , nil
  , maxUUID
  , namespaceDNS
  , namespaceURL
  , namespaceOID
  , namespaceX500
  , fromWords64
  , toWords64
  , toBytes
  , encodeBinary, decodeBinary
  , fromBytes
  , toString
  , fromString
  , version
  , variant
  , nextRandom
  , newRandom
  , uuidV5
  , uuidV7At
  , newV7
  ) where

import FastPrelude
import qualified Data.Binary as Bin
import Data.Word
import Data.Hex (strToBytes)
import qualified Crypto.Random as R
import qualified System.Time as Tm

-- RFC 9562 / RFC 4122 Universally Unique Identifiers:
--   - UUID v4 (random: deterministic via StdGen or OS CSPRNG via newRandom)
--   - UUID v5 (name-based SHA-1 with standard DNS/URL/OID/X500 namespaces)
--   - UUID v7 (Unix-epoch millisecond time-ordered sortable UUID)

data UUID = UUID Word64 Word64 deriving (Eq, Ord)

instance Show UUID where
  show = toString

nil :: UUID
nil = UUID 0 0

maxUUID :: UUID
maxUUID = UUID (-1) (-1)

w64 :: Int -> Int -> Word64
w64 hi lo = fromIntegral (orI (shlI hi 32) (andI lo 4294967295))

-- Standard RFC 4122 / RFC 9562 namespaces
namespaceDNS :: UUID
namespaceDNS = UUID (w64 0x6ba7b810 0x9dad11d1) (w64 0x80b400c0 0x4fd430c8)

namespaceURL :: UUID
namespaceURL = UUID (w64 0x6ba7b811 0x9dad11d1) (w64 0x80b400c0 0x4fd430c8)

namespaceOID :: UUID
namespaceOID = UUID (w64 0x6ba7b812 0x9dad11d1) (w64 0x80b400c0 0x4fd430c8)

namespaceX500 :: UUID
namespaceX500 = UUID (w64 0x6ba7b814 0x9dad11d1) (w64 0x80b400c0 0x4fd430c8)

fromWords64 :: Word64 -> Word64 -> UUID
fromWords64 = UUID

toWords64 :: UUID -> (Word64, Word64)
toWords64 (UUID hi lo) = (hi, lo)

toBytes :: UUID -> [Word8]
toBytes (UUID hi lo) =
  let h = fromIntegral hi :: Int
      l = fromIntegral lo :: Int
      buf0 = primListAlloc 16
      go i b =
        if i >= 16 then b
        else
          let byteVal = if i < 8 then andI (shrI h ((7 - i) * 8)) 255
                        else andI (shrI l ((15 - i) * 8)) 255
          in go (i + 1) (primListPoke b i (fromIntegral byteVal))
  in go 0 buf0

fromBytes :: [Word8] -> Maybe UUID
fromBytes bs =
  if length bs /= 16 then Nothing
  else
    let go i acc =
          if i >= 8 then acc
          else go (i + 1) (orI (shlI acc 8) (andI (fromIntegral (bs !! i)) 255))
        goLo i acc =
          if i >= 16 then acc
          else goLo (i + 1) (orI (shlI acc 8) (andI (fromIntegral (bs !! i)) 255))
    in Just (UUID (fromIntegral (go 0 0)) (fromIntegral (goLo 8 0)))

hexCh :: Int -> Char
hexCh n = if n < 10 then chr (ord '0' + n) else chr (ord 'a' + n - 10)

toString :: UUID -> String
toString (UUID hi lo) =
  let h = fromIntegral hi :: Int
      l = fromIntegral lo :: Int
      nib idx =
        if idx < 16 then hexCh (andI (shrI h ((15 - idx) * 4)) 15)
        else hexCh (andI (shrI l ((31 - idx) * 4)) 15)
      seg a b = map nib [a .. b]
  in seg 0 7 ++ "-" ++ seg 8 11 ++ "-" ++ seg 12 15 ++ "-" ++ seg 16 19 ++ "-" ++ seg 20 31

parseHexNibble :: Char -> Maybe Int
parseHexNibble c
  | c >= '0' && c <= '9' = Just (ord c - ord '0')
  | c >= 'a' && c <= 'f' = Just (ord c - ord 'a' + 10)
  | c >= 'A' && c <= 'F' = Just (ord c - ord 'A' + 10)
  | otherwise            = Nothing

fromString :: String -> Maybe UUID
fromString s =
  if length s /= 36 then Nothing
  else if s !! 8 /= '-' || s !! 13 /= '-' || s !! 18 /= '-' || s !! 23 /= '-' then Nothing
  else
    let hexChars = take 8 s ++ take 4 (drop 9 s) ++ take 4 (drop 14 s) ++ take 4 (drop 19 s) ++ drop 24 s
        parseHalf [] acc = Just acc
        parseHalf (c:cs) acc =
          case parseHexNibble c of
            Nothing -> Nothing
            Just v  -> parseHalf cs (orI (shlI acc 4) v)
    in case (parseHalf (take 16 hexChars) 0, parseHalf (drop 16 hexChars) 0) of
         (Just h, Just l) -> Just (UUID (fromIntegral h) (fromIntegral l))
         _                -> Nothing

version :: UUID -> Int
version (UUID hi _) = andI (shrI (fromIntegral hi) 12) 15

variant :: UUID -> Int
variant (UUID _ lo) = andI (shrI (fromIntegral lo) 62) 3

stampVerVar :: Int -> Int -> Int -> UUID
stampVerVar ver hi0 lo0 =
  let hiMask = xorI (shlI 15 12) (-1)
      hi1 = orI (andI hi0 hiMask) (shlI (andI ver 15) 12)
      loMask = shrI (-1) 2
      lo1 = orI (andI lo0 loMask) (shlI 2 62)
  in UUID (fromIntegral hi1) (fromIntegral lo1)

-- UUID v4 (random)
nextRandom :: R.StdGen -> (UUID, R.StdGen)
nextRandom g0 =
  let (w1, g1) = R.nextWord64 g0
      (w2, g2) = R.nextWord64 g1
  in (stampVerVar 4 (fromIntegral w1) (fromIntegral w2), g2)

newRandom :: IO UUID
newRandom = do
  w1 <- R.getRandomWord64
  w2 <- R.getRandomWord64
  return (stampVerVar 4 (fromIntegral w1) (fromIntegral w2))

-- UUID v7 (Unix epoch ms timestamp + random bits)
uuidV7At :: Int -> R.StdGen -> (UUID, R.StdGen)
uuidV7At epochMs g0 =
  let (w1, g1) = R.nextWord64 g0
      (w2, g2) = R.nextWord64 g1
      ms48 = andI epochMs 281474976710655  -- 48 bits
      randA = andI (fromIntegral w1) 4095  -- 12 bits
      hi = orI (shlI ms48 16) (orI (shlI 7 12) randA)
      loMask = shrI (-1) 2
      lo = orI (andI (fromIntegral w2) loMask) (shlI 2 62)
  in (UUID (fromIntegral hi) (fromIntegral lo), g2)

newV7 :: IO UUID
newV7 = do
  ms <- Tm.getEpochMillis
  w1 <- R.getRandomWord64
  w2 <- R.getRandomWord64
  let ms48 = andI ms 281474976710655
      randA = andI (fromIntegral w1) 4095
      hi = orI (shlI ms48 16) (orI (shlI 7 12) randA)
      loMask = shrI (-1) 2
      lo = orI (andI (fromIntegral w2) loMask) (shlI 2 62)
  return (UUID (fromIntegral hi) (fromIntegral lo))

-- Minimal RFC 3174 SHA-1 for exact RFC 9562 UUID v5 compliance
m32 :: Int -> Int
m32 x = andI x 4294967295

rol32 :: Int -> Int -> Int
rol32 x n = m32 (orI (shlI x n) (shrI (m32 x) (32 - n)))

sha1Compress :: (Int, Int, Int, Int, Int) -> [Int] -> Int -> (Int, Int, Int, Int, Int)
sha1Compress (h0, h1, h2, h3, h4) msg off =
  let w0 = primListAlloc 80
      fill16 i w =
        if i >= 16 then w
        else
          let p = off + i * 4
              v = orI (orI (shlI (primPackedAt msg p) 24) (shlI (primPackedAt msg (p + 1)) 16))
                      (orI (shlI (primPackedAt msg (p + 2)) 8) (primPackedAt msg (p + 3)))
          in fill16 (i + 1) (primListPoke w i v)
      expand i w =
        if i >= 80 then w
        else
          let x = xorI (xorI (primPackedAt w (i - 3)) (primPackedAt w (i - 8)))
                       (xorI (primPackedAt w (i - 14)) (primPackedAt w (i - 16)))
          in expand (i + 1) (primListPoke w i (rol32 x 1))
      w = expand 16 (fill16 0 w0)
      rounds 80 a b c d e = (m32 (h0 + a), m32 (h1 + b), m32 (h2 + c), m32 (h3 + d), m32 (h4 + e))
      rounds i a b c d e =
        let (f, k) =
              if i < 20 then (orI (andI b c) (andI (m32 (xorI b (-1))) d), 1518500249)
              else if i < 40 then (xorI (xorI b c) d, 1859775393)
              else if i < 60 then (orI (orI (andI b c) (andI b d)) (andI c d), 2400959708)
              else (xorI (xorI b c) d, 3395469782)
            t = m32 (rol32 a 5 + f + e + k + primPackedAt w i)
        in rounds (i + 1) t a (rol32 b 30) c d
  in rounds 0 h0 h1 h2 h3 h4

sha1Bytes :: [Word8] -> (Int, Int, Int, Int, Int)
sha1Bytes bs =
  let n = length bs
      remLen = rem (n + 9) 64
      padZeros = if remLen == 0 then 0 else 64 - remLen
      tot = n + 1 + padZeros + 8
      bitLen = n * 8
      buf0 = primListAlloc tot
      copyIn i b =
        if i >= n then b
        else copyIn (i + 1) (primListPoke b i (andI (fromIntegral (bs !! i)) 255))
      zeroPad i end b =
        if i >= end then b else zeroPad (i + 1) end (primListPoke b i 0)
      putLen i b =
        if i >= 8 then b
        else putLen (i + 1) (primListPoke b (tot - 8 + i) (andI (shrI bitLen ((7 - i) * 8)) 255))
      msg = putLen 0 (zeroPad (n + 1) (tot - 8) (primListPoke (copyIn 0 buf0) n 128))
      step off st =
        if off >= tot then st
        else step (off + 64) (sha1Compress st msg off)
  in step 0 (1732584193, 4023233417, 2562383102, 271733878, 3285377520)

uuidV5 :: UUID -> String -> UUID
uuidV5 ns name =
  let input = toBytes ns ++ strToBytes name
      (h0, h1, h2, h3, _) = sha1Bytes input
      hi = orI (shlI (m32 h0) 32) (m32 h1)
      lo = orI (shlI (m32 h2) 32) (m32 h3)
  in stampVerVar 5 hi lo

-- Network byte order, no intermediate lists.
encodeBinary :: UUID -> Str
encodeBinary (UUID hi lo) = Bin.encode 16 (\w -> Bin.putWord64BE lo (Bin.putWord64BE hi w))

decodeBinary :: Str -> Maybe UUID
decodeBinary s =
  if strLen s /= 16 then Nothing else
    case (Bin.getWord64BE s 0, Bin.getWord64BE s 8) of
      (Just hi, Just lo) -> Just (UUID hi lo)
      _ -> Nothing
