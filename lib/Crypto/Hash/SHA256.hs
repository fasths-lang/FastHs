module Crypto.Hash.SHA256
  ( sha256Bytes
  , sha256
  , sha256Hex
  , sha256Str
  , sha256Chunks
  , sha224Bytes
  , sha224
  , sha224Hex
  , sha224Str
  , sha224Chunks
  ) where

import FastPrelude
import Data.Hex (encodeHex)
import Data.Word (Word8)

-- FIPS 180-4. Str and chunk APIs consume and return raw bytes, with no
-- character conversion, delimiters or hexadecimal encoding.
sha2Str :: Int -> Str -> Str
sha2Str = _primitive "fast.sha2Str"

sha2Chunks :: Int -> [Str] -> Str
sha2Chunks = _primitive "fast.sha2Chunks"

sha2Bytes :: Int -> [Word8] -> Str
sha2Bytes = _primitive "fast.sha2Bytes"

sha256Str :: Str -> Str
sha256Str = sha2Str 256

sha224Str :: Str -> Str
sha224Str = sha2Str 224

-- Hash the concatenation in list order, without allocating that string.
sha256Chunks :: [Str] -> Str
sha256Chunks = sha2Chunks 256

sha224Chunks :: [Str] -> Str
sha224Chunks = sha2Chunks 224

digestBytes :: Str -> [Word8]
digestBytes s =
  let n = strLen s
      go i b = if i >= n then b
               else go (i + 1) (primListPoke b i (fromIntegral (ord (strAt s i))))
  in go 0 (primListAlloc n)

sha256Bytes :: [Word8] -> [Word8]
sha256Bytes xs = digestBytes (sha2Bytes 256 xs)

sha256 :: String -> [Word8]
sha256 s = digestBytes (sha256Str (strFromChars s))

sha256Hex :: String -> String
sha256Hex = encodeHex . sha256

sha224Bytes :: [Word8] -> [Word8]
sha224Bytes xs = digestBytes (sha2Bytes 224 xs)

sha224 :: String -> [Word8]
sha224 s = digestBytes (sha224Str (strFromChars s))

sha224Hex :: String -> String
sha224Hex = encodeHex . sha224
