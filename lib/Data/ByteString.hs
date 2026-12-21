-- Immutable raw bytes. Slices borrow their source region.
module Data.ByteString
  ( ByteString, fromStr, toStr, pack, unpack, length, slice, index, fixedASCII ) where

import FastPrelude hiding (length, toStr)
import qualified FastPrelude as P
import Data.Word (Word8)
import qualified Data.Binary as B

newtype ByteString = Bytes Str

fromStr :: Str -> ByteString
fromStr = Bytes

toStr :: ByteString -> Str
toStr (Bytes s) = s

pack :: [Word8] -> ByteString
pack xs =
  let go [] _ buf = Bytes buf
      go (b:bs) i buf = go bs (i+1) (primStrPoke buf i (chr (fromIntegral b)))
  in go xs 0 (primStrAlloc (P.length xs))

unpack :: ByteString -> [Word8]
unpack (Bytes s) = map (\i -> fromIntegral (ord (strAt s i))) [0 .. strLen s - 1]

length :: ByteString -> Int
length (Bytes s) = strLen s

slice :: Int -> Int -> ByteString -> Maybe ByteString
slice off n (Bytes s) = fmap Bytes (B.getBytes s off n)

index :: ByteString -> Int -> Maybe Word8
index (Bytes s) = B.getWord8 s

fixedASCII :: Int -> ByteString -> Bool
fixedASCII width (Bytes s) =
  let go i = if i == width then True else
               let c = ord (strAt s i) in c >= 32 && c <= 126 && go (i+1)
  in width >= 0 && width == strLen s && go 0
