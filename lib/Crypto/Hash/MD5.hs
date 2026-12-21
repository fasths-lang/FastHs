module Crypto.Hash.MD5
  ( md5Bytes
  , md5
  , md5Hex
  ) where

import FastPrelude
import Data.Word
import Data.Hex (encodeHex, strToBytes)

-- RFC 1321 MD5 message digest (pure FastHs, zero-malloc).

m32 :: Int -> Int
m32 x = andI x 4294967295

rotl32 :: Int -> Int -> Int
rotl32 x n = m32 (orI (shlI x n) (shrI x (32 - n)))

md5K :: [Int]
md5K =
  let xs =
        [ 0xd76aa478, 0xe8c7b756, 0x242070db, 0xc1bdceee, 0xf57c0faf, 0x4787c62a, 0xa8304613, 0xfd469501
        , 0x698098d8, 0x8b44f7af, 0xffff5bb1, 0x895cd7be, 0x6b901122, 0xfd987193, 0xa679438e, 0x49b40821
        , 0xf61e2562, 0xc040b340, 0x265e5a51, 0xe9b6c7aa, 0xd62f105d, 0x02441453, 0xd8a1e681, 0xe7d3fbc8
        , 0x21e1cde6, 0xc33707d6, 0xf4d50d87, 0x455a14ed, 0xa9e3e905, 0xfcefa3f8, 0x676f02d9, 0x8d2a4c8a
        , 0xfffa3942, 0x8771f681, 0x6d9d6122, 0xfde5380c, 0xa4beea44, 0x4bdecfa9, 0xf6bb4b60, 0xbebfbc70
        , 0x289b7ec6, 0xeaa127fa, 0xd4ef3085, 0x04881d05, 0xd9d4d039, 0xe6db99e5, 0x1fa27cf8, 0xc4ac5665
        , 0xf4292244, 0x432aff97, 0xab9423a7, 0xfc93a039, 0x655b59c3, 0x8f0ccc92, 0xffeff47d, 0x85845dd1
        , 0x6fa87e4f, 0xfe2ce6e0, 0xa3014314, 0x4e0811a1, 0xf7537e82, 0xbd3af235, 0x2ad7d2bb, 0xeb86d391
        ]
      buf0 = primListAlloc 64
      fill _ [] b = b
      fill i (v:vs) b = fill (i + 1) vs (primListPoke b i v)
  in fill 0 xs buf0

md5S :: [Int]
md5S =
  let xs =
        [ 7, 12, 17, 22, 7, 12, 17, 22, 7, 12, 17, 22, 7, 12, 17, 22
        , 5,  9, 14, 20, 5,  9, 14, 20, 5,  9, 14, 20, 5,  9, 14, 20
        , 4, 11, 16, 23, 4, 11, 16, 23, 4, 11, 16, 23, 4, 11, 16, 23
        , 6, 10, 15, 21, 6, 10, 15, 21, 6, 10, 15, 21, 6, 10, 15, 21
        ]
      buf0 = primListAlloc 64
      fill _ [] b = b
      fill i (v:vs) b = fill (i + 1) vs (primListPoke b i v)
  in fill 0 xs buf0

padMd5 :: [Word8] -> ([Word8], Int)
padMd5 msg =
  let n = length msg
      bitLen = n * 8
      rem64 = (n + 9) `rem` 64
      padZeros = if rem64 == 0 then 0 else 64 - rem64
      total = n + 9 + padZeros
      buf0 = primListAlloc total
      copySrc =
        let m = abs (primListSpan msg)
        in if m /= 0 then
             let go i b = if i >= m then b else go (i + 1) (primListPoke b i (primPackedAt msg i))
             in go 0 buf0
           else
             let go _ [] b = b
                 go i (x:xs) b = go (i + 1) xs (primListPoke b i x)
             in go 0 msg buf0
      buf1 = primListPoke copySrc n (fromIntegral (128 :: Int))
      zeroFill i b = if i >= total - 8 then b else zeroFill (i + 1) (primListPoke b i 0)
      buf2 = zeroFill (n + 1) buf1
      writeLen k b =
        if k >= 8 then b
        else
          let byteVal = andI (shrI bitLen (k * 8)) 255
          in writeLen (k + 1) (primListPoke b (total - 8 + k) (fromIntegral byteVal))
  in (writeLen 0 buf2, total)

data Md5State = Md5State Int Int Int Int

compressMd5 :: [Int] -> [Int] -> [Word8] -> Int -> Md5State -> Md5State
compressMd5 ktbl stbl buf off (Md5State a0 b0 c0 d0) =
  let mArr0 = primListAlloc 16
      bAt i = fromIntegral (primPackedAt buf (off + i)) :: Int
      loadM i w =
        if i >= 16 then w
        else
          let j = i * 4
              v = orI (bAt j) (orI (shlI (bAt (j + 1)) 8) (orI (shlI (bAt (j + 2)) 16) (shlI (bAt (j + 3)) 24)))
          in loadM (i + 1) (primListPoke w i v)
      mArr = loadM 0 mArr0
      not32 x = m32 (xorI x 4294967295)
      step i a b c d =
        if i >= 64 then
          Md5State (m32 (a0 + a)) (m32 (b0 + b)) (m32 (c0 + c)) (m32 (d0 + d))
        else
          let (f, g) =
                if i < 16 then (orI (andI b c) (andI (not32 b) d), i)
                else if i < 32 then (orI (andI d b) (andI (not32 d) c), (5 * i + 1) `rem` 16)
                else if i < 48 then (xorI (xorI b c) d, (3 * i + 5) `rem` 16)
                else (xorI c (orI b (not32 d)), (7 * i) `rem` 16)
              tmp = m32 (a + f + primPackedAt ktbl i + primPackedAt mArr g)
              b'  = m32 (b + rotl32 tmp (primPackedAt stbl i))
          in step (i + 1) d b' b c
  in step 0 a0 b0 c0 d0

md5Bytes :: [Word8] -> [Word8]
md5Bytes msg =
  let ktbl = md5K
      stbl = md5S
      (padded, total) = padMd5 msg
      loop off st =
        if off >= total then st
        else loop (off + 64) (compressMd5 ktbl stbl padded off st)
      Md5State a b c d = loop 0 (Md5State 0x67452301 0xefcdab89 0x98badcfe 0x10325476)
      buf0 = primListAlloc 16
      putLE o w acc =
        let acc1 = primListPoke acc  o       (fromIntegral (andI w 255))
            acc2 = primListPoke acc1 (o + 1) (fromIntegral (andI (shrI w 8)  255))
            acc3 = primListPoke acc2 (o + 2) (fromIntegral (andI (shrI w 16) 255))
        in primListPoke acc3 (o + 3) (fromIntegral (andI (shrI w 24) 255))
  in putLE 12 d (putLE 8 c (putLE 4 b (putLE 0 a buf0)))

md5 :: String -> [Word8]
md5 = md5Bytes . strToBytes

md5Hex :: String -> String
md5Hex = encodeHex . md5
