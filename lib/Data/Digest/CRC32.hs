module Data.Digest.CRC32
  ( crc32
  , crc32Str
  , crc32Hex
  , crc32Update
  , crc32c
  , crc32cStr
  , crc32cUpdate
  , adler32
  , adler32Str
  , adler32Update
  ) where

import FastPrelude
import Data.Word
import Data.Hex (strToBytes)

-- Fast reflected CRC-32 (IEEE 802.3), CRC-32C (Castagnoli), and Adler-32 (RFC 1950).
-- Pure strict FastHs, zero malloc, zero GC.

polyIEEE :: Int
polyIEEE = 3988292384  -- 0xEDB88320

polyCastagnoli :: Int
polyCastagnoli = 2197175160  -- 0x82F63B78

crc32Entry :: Int -> Int -> Int
crc32Entry poly idx = go 8 idx
  where
    go 0 c = c
    go k c =
      let c1 = if andI c 1 /= 0 then xorI (shrI c 1) poly else shrI c 1
      in go (k - 1) c1

mkCrcTable :: Int -> [Int]
mkCrcTable poly =
  let buf0 = primListAlloc 256
      go i b = if i >= 256 then b else go (i + 1) (primListPoke b i (crc32Entry poly i))
  in go 0 buf0

crcUpdateRaw :: Int -> Int -> [Word8] -> Int
crcUpdateRaw poly initCrc bs =
  let tbl = mkCrcTable poly
      step c b =
        let idx = andI (xorI c (fromIntegral b)) 255
        in xorI (shrI c 8) (primPackedAt tbl idx)
      c0 = xorI (andI initCrc 4294967295) 4294967295
      c1 = foldl step c0 bs
  in andI (xorI c1 4294967295) 4294967295

crc32Update :: Word32 -> [Word8] -> Word32
crc32Update prev bs = fromIntegral (crcUpdateRaw polyIEEE (fromIntegral prev) bs)

crc32 :: [Word8] -> Word32
crc32 bs = fromIntegral (crcUpdateRaw polyIEEE 0 bs)

crc32Str :: String -> Word32
crc32Str s = crc32 (strToBytes s)

hexNib :: Int -> Char
hexNib n = if n < 10 then chr (ord '0' + n) else chr (ord 'a' + n - 10)

word32ToHex :: Word32 -> String
word32ToHex w =
  let v = fromIntegral w :: Int
      go i acc = if i >= 8 then acc else go (i + 1) (hexNib (andI (shrI v (i * 4)) 15) : acc)
  in go 0 []

crc32Hex :: String -> String
crc32Hex s = word32ToHex (crc32Str s)

crc32cUpdate :: Word32 -> [Word8] -> Word32
crc32cUpdate prev bs = fromIntegral (crcUpdateRaw polyCastagnoli (fromIntegral prev) bs)

crc32c :: [Word8] -> Word32
crc32c bs = fromIntegral (crcUpdateRaw polyCastagnoli 0 bs)

crc32cStr :: String -> Word32
crc32cStr s = crc32c (strToBytes s)

adler32Update :: Word32 -> [Word8] -> Word32
adler32Update prev bs =
  let v0 = fromIntegral prev :: Int
      s10 = andI v0 65535
      s20 = andI (shrI v0 16) 65535
      go s1 s2 [] = fromIntegral (orI (shlI (rem s2 65521) 16) (rem s1 65521))
      go s1 s2 (b:rs) =
        let s1' = s1 + (fromIntegral b :: Int)
            s2' = s2 + s1'
            s1n = if s1' >= 65521 then s1' - 65521 else s1'
            s2n = if s2' >= 65521 then s2' - 65521 else s2'
        in go s1n s2n rs
      n = abs (primListSpan bs)
  in if n /= 0 then
       -- Accumulate at most 8192 bytes between reductions. Starting
       -- from two 16-bit halves, even the second sum stays below 2^35.
       let chunk i end s1 s2 =
             if i == end then
               let a = rem s1 65521
                   b = rem s2 65521
               in if end == n then fromIntegral (orI (shlI b 16) a)
                  else chunk i (min n (end+8192)) a b
             else let next = s1 + (fromIntegral (primPackedAt bs i) :: Int)
                  in chunk (i+1) end next (s2+next)
       in chunk 0 (min n 8192) s10 s20
     else go s10 s20 bs

adler32 :: [Word8] -> Word32
adler32 bs = adler32Update 1 bs

adler32Str :: String -> Word32
adler32Str s = adler32 (strToBytes s)
