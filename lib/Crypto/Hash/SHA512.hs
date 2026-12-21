module Crypto.Hash.SHA512
  ( sha512Bytes
  , sha512
  , sha512Hex
  , sha384Bytes
  , sha384
  , sha384Hex
  ) where

import FastPrelude
import Data.Word
import Data.Hex (encodeHex, strToBytes)

-- FIPS 180-4 SHA-512 & SHA-384 (native 64-bit registers, zero-malloc, packed schedule).

w64 :: Int -> Int -> Int
w64 hi lo = orI (shlI hi 32) lo

rotr64 :: Int -> Int -> Int
rotr64 x n = orI (shrI x n) (shlI x (64 - n))

sha512K :: [Int]
sha512K =
  let xs =
        [ w64 0x428a2f98 0xd728ae22, w64 0x71374491 0x23ef65cd, w64 0xb5c0fbcf 0xec4d3b2f, w64 0xe9b5dba5 0x8189dbbc
        , w64 0x3956c25b 0xf348b538, w64 0x59f111f1 0xb605d019, w64 0x923f82a4 0xaf194f9b, w64 0xab1c5ed5 0xda6d8118
        , w64 0xd807aa98 0xa3030242, w64 0x12835b01 0x45706fbe, w64 0x243185be 0x4ee4b28c, w64 0x550c7dc3 0xd5ffb4e2
        , w64 0x72be5d74 0xf27b896f, w64 0x80deb1fe 0x3b1696b1, w64 0x9bdc06a7 0x25c71235, w64 0xc19bf174 0xcf692694
        , w64 0xe49b69c1 0x9ef14ad2, w64 0xefbe4786 0x384f25e3, w64 0x0fc19dc6 0x8b8cd5b5, w64 0x240ca1cc 0x77ac9c65
        , w64 0x2de92c6f 0x592b0275, w64 0x4a7484aa 0x6ea6e483, w64 0x5cb0a9dc 0xbd41fbd4, w64 0x76f988da 0x831153b5
        , w64 0x983e5152 0xee66dfab, w64 0xa831c66d 0x2db43210, w64 0xb00327c8 0x98fb213f, w64 0xbf597fc7 0xbeef0ee4
        , w64 0xc6e00bf3 0x3da88fc2, w64 0xd5a79147 0x930aa725, w64 0x06ca6351 0xe003826f, w64 0x14292967 0x0a0e6e70
        , w64 0x27b70a85 0x46d22ffc, w64 0x2e1b2138 0x5c26c926, w64 0x4d2c6dfc 0x5ac42aed, w64 0x53380d13 0x9d95b3df
        , w64 0x650a7354 0x8baf63de, w64 0x766a0abb 0x3c77b2a8, w64 0x81c2c92e 0x47edaee6, w64 0x92722c85 0x1482353b
        , w64 0xa2bfe8a1 0x4cf10364, w64 0xa81a664b 0xbc423001, w64 0xc24b8b70 0xd0f89791, w64 0xc76c51a3 0x0654be30
        , w64 0xd192e819 0xd6ef5218, w64 0xd6990624 0x5565a910, w64 0xf40e3585 0x5771202a, w64 0x106aa070 0x32bbd1b8
        , w64 0x19a4c116 0xb8d2d0c8, w64 0x1e376c08 0x5141ab53, w64 0x2748774c 0xdf8eeb99, w64 0x34b0bcb5 0xe19b48a8
        , w64 0x391c0cb3 0xc5c95a63, w64 0x4ed8aa4a 0xe3418acb, w64 0x5b9cca4f 0x7763e373, w64 0x682e6ff3 0xd6b2b8a3
        , w64 0x748f82ee 0x5defb2fc, w64 0x78a5636f 0x43172f60, w64 0x84c87814 0xa1f0ab72, w64 0x8cc70208 0x1a6439ec
        , w64 0x90befffa 0x23631e28, w64 0xa4506ceb 0xde82bde9, w64 0xbef9a3f7 0xb2c67915, w64 0xc67178f2 0xe372532b
        , w64 0xca273ece 0xea26619c, w64 0xd186b8c7 0x21c0c207, w64 0xeada7dd6 0xcde0eb1e, w64 0xf57d4f7f 0xee6ed178
        , w64 0x06f067aa 0x72176fba, w64 0x0a637dc5 0xa2c898a6, w64 0x113f9804 0xbef90dae, w64 0x1b710b35 0x131c471b
        , w64 0x28db77f5 0x23047d84, w64 0x32caab7b 0x40c72493, w64 0x3c9ebe0a 0x15c9bebc, w64 0x431d67c4 0x9c100d4c
        , w64 0x4cc5d4be 0xcb3e42b6, w64 0x597f299c 0xfc657e2a, w64 0x5fcb6fab 0x3ad6faec, w64 0x6c44198c 0x4a475817
        ]
      buf0 = primListAlloc 80
      fill _ [] b = b
      fill i (v:vs) b = fill (i + 1) vs (primListPoke b i v)
  in fill 0 xs buf0

padMsg128 :: [Word8] -> ([Word8], Int)
padMsg128 msg =
  let n = length msg
      bitLen = n * 8
      rem128 = (n + 17) `rem` 128
      padZeros = if rem128 == 0 then 0 else 128 - rem128
      total = n + 17 + padZeros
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
          let byteVal = andI (shrI bitLen ((7 - k) * 8)) 255
          in writeLen (k + 1) (primListPoke b (total - 8 + k) (fromIntegral byteVal))
  in (writeLen 0 buf2, total)

data State8 = State8 Int Int Int Int Int Int Int Int

compressBlock64 :: [Int] -> [Word8] -> Int -> State8 -> State8
compressBlock64 ktbl buf off (State8 h0 h1 h2 h3 h4 h5 h6 h7) =
  let w0 = primListAlloc 80
      bAt i = fromIntegral (primPackedAt buf (off + i)) :: Int
      loadW i w =
        if i >= 16 then w
        else
          let j = i * 8
              hi = orI (shlI (bAt j) 24) (orI (shlI (bAt (j + 1)) 16) (orI (shlI (bAt (j + 2)) 8) (bAt (j + 3))))
              lo = orI (shlI (bAt (j + 4)) 24) (orI (shlI (bAt (j + 5)) 16) (orI (shlI (bAt (j + 6)) 8) (bAt (j + 7))))
          in loadW (i + 1) (primListPoke w i (w64 hi lo))
      expandW i w =
        if i >= 80 then w
        else
          let wm15 = primPackedAt w (i - 15)
              wm2  = primPackedAt w (i - 2)
              s0   = xorI (xorI (rotr64 wm15 1) (rotr64 wm15 8)) (shrI wm15 7)
              s1   = xorI (xorI (rotr64 wm2 19) (rotr64 wm2 61)) (shrI wm2 6)
              val  = primPackedAt w (i - 16) + s0 + primPackedAt w (i - 7) + s1
          in expandW (i + 1) (primListPoke w i val)
      wArr = expandW 16 (loadW 0 w0)
      step i a b c d e f g h =
        if i >= 80 then
          State8 (h0 + a) (h1 + b) (h2 + c) (h3 + d)
                 (h4 + e) (h5 + f) (h6 + g) (h7 + h)
        else
          let s1    = xorI (xorI (rotr64 e 14) (rotr64 e 18)) (rotr64 e 41)
              ch    = xorI (andI e f) (andI (xorI e (-1)) g)
              temp1 = h + s1 + ch + primPackedAt ktbl i + primPackedAt wArr i
              s0    = xorI (xorI (rotr64 a 28) (rotr64 a 34)) (rotr64 a 39)
              maj   = xorI (xorI (andI a b) (andI a c)) (andI b c)
              temp2 = s0 + maj
          in step (i + 1) (temp1 + temp2) a b c (d + temp1) e f g
  in step 0 h0 h1 h2 h3 h4 h5 h6 h7

emitWords64 :: [Int] -> [Word8]
emitWords64 ws =
  let n = length ws
      buf0 = primListAlloc (n * 8)
      go _ [] b = b
      go i (w:rest) b =
        let o = i * 8
            putByte k acc =
              if k >= 8 then acc
              else putByte (k + 1) (primListPoke acc (o + k) (fromIntegral (andI (shrI w ((7 - k) * 8)) 255)))
        in go (i + 1) rest (putByte 0 b)
  in go 0 ws buf0

runSha512 :: State8 -> Int -> [Word8] -> [Word8]
runSha512 initSt outWords msg =
  let ktbl = sha512K
      (padded, total) = padMsg128 msg
      loop off st =
        if off >= total then st
        else loop (off + 128) (compressBlock64 ktbl padded off st)
      State8 h0 h1 h2 h3 h4 h5 h6 h7 = loop 0 initSt
  in emitWords64 (take outWords [h0, h1, h2, h3, h4, h5, h6, h7])

sha512Bytes :: [Word8] -> [Word8]
sha512Bytes =
  runSha512
    (State8 (w64 0x6a09e667 0xf3bcc908) (w64 0xbb67ae85 0x84caa73b)
            (w64 0x3c6ef372 0xfe94f82b) (w64 0xa54ff53a 0x5f1d36f1)
            (w64 0x510e527f 0xade682d1) (w64 0x9b05688c 0x2b3e6c1f)
            (w64 0x1f83d9ab 0xfb41bd6b) (w64 0x5be0cd19 0x137e2179)) 8

sha512 :: String -> [Word8]
sha512 = sha512Bytes . strToBytes

sha512Hex :: String -> String
sha512Hex = encodeHex . sha512

sha384Bytes :: [Word8] -> [Word8]
sha384Bytes =
  runSha512
    (State8 (w64 0xcbbb9d5d 0xc1059ed8) (w64 0x629a292a 0x367cd507)
            (w64 0x9159015a 0x3070dd17) (w64 0x152fecd8 0xf70e5939)
            (w64 0x67332667 0xffc00b31) (w64 0x8eb44a87 0x68581511)
            (w64 0xdb0c2e0d 0x64f98fa7) (w64 0x47b5481d 0xbefa4fa4)) 6

sha384 :: String -> [Word8]
sha384 = sha384Bytes . strToBytes

sha384Hex :: String -> String
sha384Hex = encodeHex . sha384
