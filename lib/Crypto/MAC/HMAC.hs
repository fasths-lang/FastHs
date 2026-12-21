module Crypto.MAC.HMAC
  ( hmac
  , hmacSha256Bytes
  , hmacSha256
  , hmacSha256Hex
  , hmacSha512Bytes
  , hmacSha512
  , hmacSha512Hex
  , hmacMd5Bytes
  , hmacMd5
  , hmacMd5Hex
  , constTimeEq
  ) where

import FastPrelude
import Data.Word
import Data.Bits (xor)
import Data.Hex (encodeHex, strToBytes)
import Crypto.Hash.SHA256 (sha256Bytes)
import Crypto.Hash.SHA512 (sha512Bytes)
import Crypto.Hash.MD5 (md5Bytes)

-- RFC 2104 Keyed-Hashing for Message Authentication (HMAC).
hmac :: ([Word8] -> [Word8]) -> Int -> [Word8] -> [Word8] -> [Word8]
hmac hashFn blockSize key msg =
  let k0 = if length key > blockSize then hashFn key else key
      kPad = k0 ++ replicate (blockSize - length k0) 0
      oKeyPad = map (\b -> xor b 0x5c) kPad
      iKeyPad = map (\b -> xor b 0x36) kPad
  in hashFn (oKeyPad ++ hashFn (iKeyPad ++ msg))

hmacSha256Bytes :: [Word8] -> [Word8] -> [Word8]
hmacSha256Bytes = hmac sha256Bytes 64

hmacSha256 :: String -> String -> [Word8]
hmacSha256 k m = hmacSha256Bytes (strToBytes k) (strToBytes m)

hmacSha256Hex :: String -> String -> String
hmacSha256Hex k m = encodeHex (hmacSha256 k m)

hmacSha512Bytes :: [Word8] -> [Word8] -> [Word8]
hmacSha512Bytes = hmac sha512Bytes 128

hmacSha512 :: String -> String -> [Word8]
hmacSha512 k m = hmacSha512Bytes (strToBytes k) (strToBytes m)

hmacSha512Hex :: String -> String -> String
hmacSha512Hex k m = encodeHex (hmacSha512 k m)

hmacMd5Bytes :: [Word8] -> [Word8] -> [Word8]
hmacMd5Bytes = hmac md5Bytes 64

hmacMd5 :: String -> String -> [Word8]
hmacMd5 k m = hmacMd5Bytes (strToBytes k) (strToBytes m)

hmacMd5Hex :: String -> String -> String
hmacMd5Hex k m = encodeHex (hmacMd5 k m)

-- Constant-time byte-sequence comparison (prevents timing side-channels on MACs).
constTimeEq :: [Word8] -> [Word8] -> Bool
constTimeEq a b =
  if length a /= length b then False
  else
    let go []     []     diff = diff == 0
        go (x:xs) (y:ys) diff = go xs ys (orI diff (xorI (fromIntegral x) (fromIntegral y)))
        go _      _      _    = False
    in go a b 0
