module Crypto.KDF.PBKDF2
  ( pbkdf2Sha256Bytes
  , pbkdf2Sha256
  , pbkdf2Sha256Hex
  ) where

import FastPrelude
import Data.Word
import Data.Bits (xor)
import Data.Hex (encodeHex, strToBytes)
import Crypto.MAC.HMAC (hmacSha256Bytes)

-- RFC 2898 / RFC 8018 PBKDF2-HMAC-SHA256 Key Derivation Function.

be32 :: Int -> [Word8]
be32 i =
  [ fromIntegral (andI (shrI i 24) 255)
  , fromIntegral (andI (shrI i 16) 255)
  , fromIntegral (andI (shrI i 8)  255)
  , fromIntegral (andI i 255)
  ]

xorBytes :: [Word8] -> [Word8] -> [Word8]
xorBytes = zipWith xor

deriveBlock :: [Word8] -> [Word8] -> Int -> Int -> [Word8]
deriveBlock pass salt iters blkIdx =
  let u1 = hmacSha256Bytes pass (salt ++ be32 blkIdx)
      go k uPrev acc =
        if k >= iters then acc
        else
          let uNext = hmacSha256Bytes pass uPrev
          in go (k + 1) uNext (xorBytes acc uNext)
  in go 1 u1 u1

pbkdf2Sha256Bytes :: [Word8] -> [Word8] -> Int -> Int -> [Word8]
pbkdf2Sha256Bytes pass salt iters dkLen
  | iters <= 0 || dkLen <= 0 = []
  | otherwise =
      let blocks = (dkLen + 31) `quot` 32
          go b acc =
            if b > blocks then take dkLen (concat (reverse acc))
            else go (b + 1) (deriveBlock pass salt iters b : acc)
      in go 1 []

pbkdf2Sha256 :: String -> String -> Int -> Int -> [Word8]
pbkdf2Sha256 pass salt = pbkdf2Sha256Bytes (strToBytes pass) (strToBytes salt)

pbkdf2Sha256Hex :: String -> String -> Int -> Int -> String
pbkdf2Sha256Hex pass salt iters dkLen = encodeHex (pbkdf2Sha256 pass salt iters dkLen)
