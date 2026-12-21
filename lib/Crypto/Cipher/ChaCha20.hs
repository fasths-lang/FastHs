module Crypto.Cipher.ChaCha20
  ( chacha20Block
  , chacha20Crypt
  , poly1305
  , aeadEncrypt
  , aeadDecrypt
  ) where

import FastPrelude
import Data.Word
import Data.Bits (xor, shiftL)
import Crypto.MAC.HMAC (constTimeEq)

-- RFC 8439 ChaCha20 Stream Cipher, Poly1305 MAC, and ChaCha20-Poly1305 AEAD.

m32 :: Int -> Int
m32 x = andI x 4294967295

rotl32 :: Int -> Int -> Int
rotl32 x n = m32 (orI (shlI x n) (shrI x (32 - n)))

loadLE32 :: [Word8] -> Int -> Int
loadLE32 bs off =
  let b0 = fromIntegral (primPackedAt bs off) :: Int
      b1 = fromIntegral (primPackedAt bs (off + 1)) :: Int
      b2 = fromIntegral (primPackedAt bs (off + 2)) :: Int
      b3 = fromIntegral (primPackedAt bs (off + 3)) :: Int
  in orI b0 (orI (shlI b1 8) (orI (shlI b2 16) (shlI b3 24)))

toPackedW8 :: [Word8] -> [Word8]
toPackedW8 xs =
  let n = abs (primListSpan xs)
  in if n /= 0 then xs
     else
       let m = length xs
           buf0 = primListAlloc m
           go _ [] b = b
           go i (w:ws) b = go (i + 1) ws (primListPoke b i w)
       in go 0 xs buf0

quarterRound :: Int -> Int -> Int -> Int -> [Int] -> [Int]
quarterRound ai bi ci di st =
  let a0 = primPackedAt st ai
      b0 = primPackedAt st bi
      c0 = primPackedAt st ci
      d0 = primPackedAt st di
      a1 = m32 (a0 + b0); d1 = rotl32 (xorI d0 a1) 16
      c1 = m32 (c0 + d1); b1 = rotl32 (xorI b0 c1) 12
      a2 = m32 (a1 + b1); d2 = rotl32 (xorI d1 a2) 8
      c2 = m32 (c1 + d2); b2 = rotl32 (xorI b1 c2) 7
      s1 = primListPoke st ai a2
      s2 = primListPoke s1 bi b2
      s3 = primListPoke s2 ci c2
  in primListPoke s3 di d2

doubleRound :: [Int] -> [Int]
doubleRound s0 =
  let s1 = quarterRound 0 4  8 12 s0
      s2 = quarterRound 1 5  9 13 s1
      s3 = quarterRound 2 6 10 14 s2
      s4 = quarterRound 3 7 11 15 s3
      s5 = quarterRound 0 5 10 15 s4
      s6 = quarterRound 1 6 11 12 s5
      s7 = quarterRound 2 7  8 13 s6
  in quarterRound 3 4  9 14 s7

chacha20Block :: [Word8] -> Int -> [Word8] -> [Word8]
chacha20Block key0 counter nonce0 =
  let key   = toPackedW8 key0
      nonce = toPackedW8 nonce0
      st0   = primListAlloc 16
      p k v s = primListPoke s k v
      initSt =
        p 0  0x61707865 (p 1  0x3320646e (p 2  0x79622d32 (p 3  0x6b206574
       (p 4  (loadLE32 key 0)   (p 5  (loadLE32 key 4)   (p 6  (loadLE32 key 8)   (p 7  (loadLE32 key 12)
       (p 8  (loadLE32 key 16)  (p 9  (loadLE32 key 20)  (p 10 (loadLE32 key 24)  (p 11 (loadLE32 key 28)
       (p 12 (m32 counter)      (p 13 (loadLE32 nonce 0) (p 14 (loadLE32 nonce 4) (p 15 (loadLE32 nonce 8) st0)))))))))))))))
      -- Clone initSt into working state
      cloneSt =
        let cp i b = if i >= 16 then b else cp (i + 1) (primListPoke b i (primPackedAt initSt i))
        in cp 0 (primListAlloc 16)
      runRounds 0 s = s
      runRounds k s = runRounds (k - 1) (doubleRound s)
      finalSt = runRounds 10 cloneSt
      out0 = primListAlloc 64
      emit i acc =
        if i >= 16 then acc
        else
          let w = m32 (primPackedAt finalSt i + primPackedAt initSt i)
              o = i * 4
              a1 = primListPoke acc  o       (fromIntegral (andI w 255))
              a2 = primListPoke a1   (o + 1) (fromIntegral (andI (shrI w 8)  255))
              a3 = primListPoke a2   (o + 2) (fromIntegral (andI (shrI w 16) 255))
              a4 = primListPoke a3   (o + 3) (fromIntegral (andI (shrI w 24) 255))
          in emit (i + 1) a4
  in emit 0 out0

-- RFC 8439 ChaCha20 encryption / decryption (key: 32 bytes, nonce: 12 bytes).
chacha20Crypt :: [Word8] -> Int -> [Word8] -> [Word8] -> Either String [Word8]
chacha20Crypt key counter nonce input =
  if length key /= 32 then Left "Crypto.Cipher.ChaCha20: key must be 32 bytes"
  else if length nonce /= 12 then Left "Crypto.Cipher.ChaCha20: nonce must be 12 bytes"
  else
    let go [] _ acc = Right (concat (reverse acc))
        go xs ctr acc =
          let chunk = take 64 xs
              ks    = chacha20Block key ctr nonce
              out   = zipWith xor chunk ks
          in go (drop 64 xs) (ctr + 1) (out : acc)
    in go input counter []

-- =========================================================================
-- RFC 8439 Poly1305 One-Time Authenticator
-- =========================================================================

leBytesToInteger :: [Word8] -> Integer
leBytesToInteger bs =
  let go []     _     acc = acc
      go (b:rs) shift acc =
        go rs (shift + 8) (acc + shiftL (fromInt (fromIntegral b :: Int)) shift)
  in go bs 0 0

integerToLE16 :: Integer -> [Word8]
integerToLE16 n0 =
  let go 16 _ acc = reverse acc
      go k  n acc =
        let (q, r) = quotRem n 256
        in go (k + 1) q (fromIntegral (integerToInt r) : acc)
  in go 0 n0 []

clampR :: [Word8] -> [Word8]
clampR rs =
  let maskAt 3  b = fromIntegral (andI (fromIntegral b) 15)
      maskAt 7  b = fromIntegral (andI (fromIntegral b) 15)
      maskAt 11 b = fromIntegral (andI (fromIntegral b) 15)
      maskAt 15 b = fromIntegral (andI (fromIntegral b) 15)
      maskAt 4  b = fromIntegral (andI (fromIntegral b) 252)
      maskAt 8  b = fromIntegral (andI (fromIntegral b) 252)
      maskAt 12 b = fromIntegral (andI (fromIntegral b) 252)
      maskAt _  b = b
      go _ [] acc = reverse acc
      go i (b:bs) acc = go (i + 1) bs (maskAt i b : acc)
  in go 0 rs []

poly1305Prime :: Integer
poly1305Prime = shiftL (1 :: Integer) 130 - 5

-- Poly1305 MAC (key: 32 bytes -> 16-byte tag).
poly1305 :: [Word8] -> [Word8] -> Either String [Word8]
poly1305 key msg =
  if length key /= 32 then Left "Crypto.Cipher.ChaCha20.poly1305: key must be 32 bytes"
  else
    let r = leBytesToInteger (clampR (take 16 key))
        s = leBytesToInteger (drop 16 key)
        p = poly1305Prime
        go [] acc = acc
        go xs acc =
          let blk = take 16 xs
              n   = leBytesToInteger (blk ++ [1])
              acc1 = ((acc + n) * r) `rem` p
          in go (drop 16 xs) acc1
        tagInt = go msg 0 + s
    in Right (integerToLE16 tagInt)

-- =========================================================================
-- RFC 8439 Section 2.8 ChaCha20-Poly1305 AEAD
-- =========================================================================

pad16 :: [Word8] -> [Word8]
pad16 xs =
  let r = length xs `rem` 16
  in if r == 0 then [] else replicate (16 - r) 0

le64 :: Int -> [Word8]
le64 n =
  let go 8 acc = reverse acc
      go k acc = go (k + 1) (fromIntegral (andI (shrI n (k * 8)) 255) : acc)
  in go 0 []

aeadMacData :: [Word8] -> [Word8] -> [Word8]
aeadMacData aad cipher =
  aad ++ pad16 aad ++ cipher ++ pad16 cipher ++ le64 (length aad) ++ le64 (length cipher)

-- Returns (ciphertext, 16-byte authentication tag).
aeadEncrypt :: [Word8] -> [Word8] -> [Word8] -> [Word8] -> Either String ([Word8], [Word8])
aeadEncrypt key nonce aad plain = do
  cipher <- chacha20Crypt key 1 nonce plain
  let otk = take 32 (chacha20Block key 0 nonce)
  tag <- poly1305 otk (aeadMacData aad cipher)
  return (cipher, tag)

-- Verifies 16-byte tag in constant time before decrypting.
aeadDecrypt :: [Word8] -> [Word8] -> [Word8] -> [Word8] -> [Word8] -> Either String [Word8]
aeadDecrypt key nonce aad cipher tag =
  if length key /= 32 then Left "Crypto.Cipher.ChaCha20.aeadDecrypt: key must be 32 bytes"
  else if length nonce /= 12 then Left "Crypto.Cipher.ChaCha20.aeadDecrypt: nonce must be 12 bytes"
  else if length tag /= 16 then Left "Crypto.Cipher.ChaCha20.aeadDecrypt: tag must be 16 bytes"
  else do
    let otk = take 32 (chacha20Block key 0 nonce)
    expectedTag <- poly1305 otk (aeadMacData aad cipher)
    if not (constTimeEq expectedTag tag) then
      Left "Crypto.Cipher.ChaCha20.aeadDecrypt: authentication tag mismatch"
    else chacha20Crypt key 1 nonce cipher
