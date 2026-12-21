module Crypto.Cipher.AES
  ( AESKey
  , aesInit
  , aesEncryptBlock
  , aesDecryptBlock
  , aesCtrCrypt
  , aesCbcEncrypt
  , aesCbcDecrypt
  ) where

import FastPrelude
import Data.Word
import Data.Bits (xor)

-- FIPS 197 AES-128 / AES-192 / AES-256 block cipher + CTR & CBC (PKCS#7) modes.
-- Pure FastHs, zero-malloc; S-box & InvS-box generated directly from GF(2^8) mod 0x11b.

gfMul :: Int -> Int -> Int
gfMul a0 b0 = go a0 b0 0 0
  where
    go _ _ p 8 = andI p 255
    go a b p i =
      let p1  = if andI b 1 /= 0 then xorI p a else p
          hi  = andI a 128
          a1  = andI (shlI a 1) 255
          a2  = if hi /= 0 then xorI a1 0x1b else a1
      in go a2 (shrI b 1) p1 (i + 1)

gfInv :: Int -> Int
gfInv 0 = 0
gfInv x = go 254 x 1
  where
    go 0 _ acc = acc
    go e b acc =
      let acc1 = if andI e 1 /= 0 then gfMul acc b else acc
      in go (shrI e 1) (gfMul b b) acc1

rotl8 :: Int -> Int -> Int
rotl8 x n = andI (orI (shlI x n) (shrI x (8 - n))) 255

sboxVal :: Int -> Int
sboxVal x =
  let b = gfInv x
  in xorI b (xorI (rotl8 b 1) (xorI (rotl8 b 2) (xorI (rotl8 b 3) (xorI (rotl8 b 4) 0x63))))

buildSBoxes :: ([Int], [Int])
buildSBoxes =
  let go i sb isb =
        if i >= 256 then (sb, isb)
        else
          let s = sboxVal i
          in go (i + 1) (primListPoke sb i s) (primListPoke isb s i)
  in go 0 (primListAlloc 256) (primListAlloc 256)

-- AESKey nr roundKeysPacked sbox invSbox
data AESKey = AESKey Int [Int] [Int] [Int]

rcon :: Int -> Int
rcon 1 = 0x01
rcon n = gfMul 2 (rcon (n - 1))

m32 :: Int -> Int
m32 x = andI x 4294967295

subWord :: [Int] -> Int -> Int
subWord sb w =
  let b0 = primPackedAt sb (andI (shrI w 24) 255)
      b1 = primPackedAt sb (andI (shrI w 16) 255)
      b2 = primPackedAt sb (andI (shrI w 8)  255)
      b3 = primPackedAt sb (andI w 255)
  in orI (shlI b0 24) (orI (shlI b1 16) (orI (shlI b2 8) b3))

rotWord :: Int -> Int
rotWord w = m32 (orI (shlI w 8) (shrI w 24))

packBytes :: [Word8] -> [Int]
packBytes xs =
  let n = length xs
      buf0 = primListAlloc n
      go _ [] b = b
      go i (w:ws) b = go (i + 1) ws (primListPoke b i (fromIntegral w))
  in go 0 xs buf0

aesInit :: [Word8] -> Either String AESKey
aesInit keyBytes =
  let klen = length keyBytes
  in if klen /= 16 && klen /= 24 && klen /= 32 then
       Left "Crypto.Cipher.AES.aesInit: key must be 16, 24, or 32 bytes"
     else
       let nk = klen `quot` 4
           nr = nk + 6
           totalW = 4 * (nr + 1)
           (sb, isb) = buildSBoxes
           kb = packBytes keyBytes
           w0 = primListAlloc totalW
           loadK i w =
             if i >= nk then w
             else
               let j = i * 4
                   v = orI (shlI (primPackedAt kb j) 24)
                           (orI (shlI (primPackedAt kb (j + 1)) 16)
                                (orI (shlI (primPackedAt kb (j + 2)) 8) (primPackedAt kb (j + 3))))
               in loadK (i + 1) (primListPoke w i v)
           expand i w =
             if i >= totalW then w
             else
               let prev = primPackedAt w (i - 1)
                   tmp =
                     if i `rem` nk == 0 then
                       xorI (subWord sb (rotWord prev)) (shlI (rcon (i `quot` nk)) 24)
                     else if nk > 6 && i `rem` nk == 4 then
                       subWord sb prev
                     else prev
                   val = xorI (primPackedAt w (i - nk)) tmp
               in expand (i + 1) (primListPoke w i val)
           rkWords = expand nk (loadK 0 w0)
           -- Flatten round key words to bytes (16 bytes per round key)
           rkBytes0 = primListAlloc (totalW * 4)
           unpackW i acc =
             if i >= totalW then acc
             else
               let w = primPackedAt rkWords i
                   o = i * 4
                   a1 = primListPoke acc  o       (andI (shrI w 24) 255)
                   a2 = primListPoke a1   (o + 1) (andI (shrI w 16) 255)
                   a3 = primListPoke a2   (o + 2) (andI (shrI w 8)  255)
                   a4 = primListPoke a3   (o + 3) (andI w 255)
               in unpackW (i + 1) a4
       in Right (AESKey nr (unpackW 0 rkBytes0) sb isb)

addRoundKey :: [Int] -> Int -> [Int] -> [Int]
addRoundKey rk roundIdx st =
  let base = roundIdx * 16
      go i b = if i >= 16 then b
               else go (i + 1) (primListPoke b i (xorI (primPackedAt b i) (primPackedAt rk (base + i))))
  in go 0 st

subBytes :: [Int] -> [Int] -> [Int]
subBytes sb st =
  let go i b = if i >= 16 then b
               else go (i + 1) (primListPoke b i (primPackedAt sb (primPackedAt b i)))
  in go 0 st

-- AES state is column-major: byte (row, col) is at index col*4 + row.
shiftRows :: [Int] -> [Int]
shiftRows s =
  let b = primListAlloc 16
      at i = primPackedAt s i
      p k v acc = primListPoke acc k v
  in p 0 (at 0) (p 1 (at 5)  (p 2 (at 10) (p 3 (at 15)
   (p 4 (at 4) (p 5 (at 9)  (p 6 (at 14) (p 7 (at 3)
   (p 8 (at 8) (p 9 (at 13) (p 10 (at 2) (p 11 (at 7)
   (p 12 (at 12) (p 13 (at 1) (p 14 (at 6) (p 15 (at 11) b)))))))))))))))

invShiftRows :: [Int] -> [Int]
invShiftRows s =
  let b = primListAlloc 16
      at i = primPackedAt s i
      p k v acc = primListPoke acc k v
  in p 0 (at 0) (p 1 (at 13) (p 2 (at 10) (p 3 (at 7)
   (p 4 (at 4) (p 5 (at 1)  (p 6 (at 14) (p 7 (at 11)
   (p 8 (at 8) (p 9 (at 5)  (p 10 (at 2) (p 11 (at 15)
   (p 12 (at 12) (p 13 (at 9) (p 14 (at 6) (p 15 (at 3) b)))))))))))))))

xtime :: Int -> Int
xtime x =
  let s = andI (shlI x 1) 255
  in if andI x 128 /= 0 then xorI s 0x1b else s

mixColumns :: [Int] -> [Int]
mixColumns s =
  let go c acc =
        if c >= 4 then acc
        else
          let o  = c * 4
              a0 = primPackedAt s o
              a1 = primPackedAt s (o + 1)
              a2 = primPackedAt s (o + 2)
              a3 = primPackedAt s (o + 3)
              t  = xorI (xorI a0 a1) (xorI a2 a3)
              r0 = xorI a0 (xorI t (xtime (xorI a0 a1)))
              r1 = xorI a1 (xorI t (xtime (xorI a1 a2)))
              r2 = xorI a2 (xorI t (xtime (xorI a2 a3)))
              r3 = xorI a3 (xorI t (xtime (xorI a3 a0)))
              b1 = primListPoke acc o r0
              b2 = primListPoke b1 (o + 1) r1
              b3 = primListPoke b2 (o + 2) r2
              b4 = primListPoke b3 (o + 3) r3
          in go (c + 1) b4
  in go 0 (primListAlloc 16)

invMixColumns :: [Int] -> [Int]
invMixColumns s =
  let go c acc =
        if c >= 4 then acc
        else
          let o  = c * 4
              a0 = primPackedAt s o
              a1 = primPackedAt s (o + 1)
              a2 = primPackedAt s (o + 2)
              a3 = primPackedAt s (o + 3)
              r0 = xorI (xorI (gfMul 14 a0) (gfMul 11 a1)) (xorI (gfMul 13 a2) (gfMul 9 a3))
              r1 = xorI (xorI (gfMul 9  a0) (gfMul 14 a1)) (xorI (gfMul 11 a2) (gfMul 13 a3))
              r2 = xorI (xorI (gfMul 13 a0) (gfMul 9  a1)) (xorI (gfMul 14 a2) (gfMul 11 a3))
              r3 = xorI (xorI (gfMul 11 a0) (gfMul 13 a1)) (xorI (gfMul 9  a2) (gfMul 14 a3))
              b1 = primListPoke acc o r0
              b2 = primListPoke b1 (o + 1) r1
              b3 = primListPoke b2 (o + 2) r2
              b4 = primListPoke b3 (o + 3) r3
          in go (c + 1) b4
  in go 0 (primListAlloc 16)

toWord8List16 :: [Int] -> [Word8]
toWord8List16 s =
  let go i b = if i >= 16 then b else go (i + 1) (primListPoke b i (fromIntegral (primPackedAt s i)))
  in go 0 (primListAlloc 16)

aesEncryptBlock :: AESKey -> [Word8] -> [Word8]
aesEncryptBlock (AESKey nr rk sb _) blk =
  if length blk /= 16 then panic "Crypto.Cipher.AES.aesEncryptBlock: block must be 16 bytes"
  else
    let st0 = addRoundKey rk 0 (packBytes blk)
        go r st =
          if r >= nr then
            addRoundKey rk nr (shiftRows (subBytes sb st))
          else
            go (r + 1) (addRoundKey rk r (mixColumns (shiftRows (subBytes sb st))))
    in toWord8List16 (go 1 st0)

aesDecryptBlock :: AESKey -> [Word8] -> [Word8]
aesDecryptBlock (AESKey nr rk _ isb) blk =
  if length blk /= 16 then panic "Crypto.Cipher.AES.aesDecryptBlock: block must be 16 bytes"
  else
    let st0 = addRoundKey rk nr (packBytes blk)
        go r st =
          if r <= 0 then
            addRoundKey rk 0 (subBytes isb (invShiftRows st))
          else
            go (r - 1) (invMixColumns (addRoundKey rk r (subBytes isb (invShiftRows st))))
    in toWord8List16 (go (nr - 1) st0)

-- Big-endian 128-bit counter increment for AES-CTR
incCtr16 :: [Word8] -> [Word8]
incCtr16 ctr =
  let go []     _     acc = acc
      go (b:bs) carry acc =
        let s = (fromIntegral b :: Int) + carry
        in go bs (if s >= 256 then 1 else 0) (fromIntegral (andI s 255) : acc)
  in go (reverse ctr) 1 []

-- AES-CTR stream encryption / decryption (symmetric; iv must be 16 bytes).
aesCtrCrypt :: AESKey -> [Word8] -> [Word8] -> Either String [Word8]
aesCtrCrypt key iv input =
  if length iv /= 16 then Left "Crypto.Cipher.AES.aesCtrCrypt: IV/nonce must be 16 bytes"
  else
    let go [] _ acc = Right (concat (reverse acc))
        go xs ctr acc =
          let chunk = take 16 xs
              rest  = drop 16 xs
              ks    = aesEncryptBlock key ctr
              out   = zipWith xor chunk ks
          in go rest (incCtr16 ctr) (out : acc)
    in go input iv []

-- AES-CBC encrypt with PKCS#7 padding (iv must be 16 bytes).
aesCbcEncrypt :: AESKey -> [Word8] -> [Word8] -> Either String [Word8]
aesCbcEncrypt key iv plain =
  if length iv /= 16 then Left "Crypto.Cipher.AES.aesCbcEncrypt: IV must be 16 bytes"
  else
    let padLen = 16 - (length plain `rem` 16)
        padded = plain ++ replicate padLen (fromIntegral padLen)
        go [] _ acc = Right (concat (reverse acc))
        go xs prev acc =
          let blk = take 16 xs
              c   = aesEncryptBlock key (zipWith xor blk prev)
          in go (drop 16 xs) c (c : acc)
    in go padded iv []

-- AES-CBC decrypt with PKCS#7 unpadding validation.
aesCbcDecrypt :: AESKey -> [Word8] -> [Word8] -> Either String [Word8]
aesCbcDecrypt key iv cipher =
  let clen = length cipher
  in if length iv /= 16 then Left "Crypto.Cipher.AES.aesCbcDecrypt: IV must be 16 bytes"
     else if clen == 0 || clen `rem` 16 /= 0 then Left "Crypto.Cipher.AES.aesCbcDecrypt: invalid ciphertext length"
     else
       let go [] _ acc = concat (reverse acc)
           go xs prev acc =
             let blk = take 16 xs
                 p   = zipWith xor (aesDecryptBlock key blk) prev
             in go (drop 16 xs) blk (p : acc)
           raw = go cipher iv []
           padByte = fromIntegral (last raw) :: Int
           n = length raw
       in if padByte < 1 || padByte > 16 || padByte > n then
            Left "Crypto.Cipher.AES.aesCbcDecrypt: invalid PKCS#7 padding"
          else
            let padSlice = drop (n - padByte) raw
            in if all (\b -> (fromIntegral b :: Int) == padByte) padSlice then
                 Right (take (n - padByte) raw)
               else Left "Crypto.Cipher.AES.aesCbcDecrypt: invalid PKCS#7 padding"
