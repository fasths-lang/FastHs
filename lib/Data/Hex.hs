module Data.Hex
  ( encodeHex
  , encodeHexStr
  , decodeHex
  , decodeHexStr
  , bytesToStr
  , strToBytes
  ) where

import FastPrelude
import Data.Word

hexDigit :: Int -> Char
hexDigit n
  | n < 10    = chr (ord '0' + n)
  | otherwise = chr (ord 'a' + (n - 10))

fromHexChar :: Char -> Maybe Int
fromHexChar c
  | c >= '0' && c <= '9' = Just (ord c - ord '0')
  | c >= 'a' && c <= 'f' = Just (ord c - ord 'a' + 10)
  | c >= 'A' && c <= 'F' = Just (ord c - ord 'A' + 10)
  | otherwise            = Nothing

strToBytes :: String -> [Word8]
strToBytes s =
  let bs = strFromChars s
      n  = strLen bs
  in if n == 0 then []
     else
       let buf0 = primListAlloc n
           go i b = if i >= n then b
                    else go (i + 1) (primListPoke b i (fromIntegral (ord (strAt bs i))))
       in go 0 buf0

bytesToStr :: [Word8] -> String
bytesToStr xs =
  let n = abs (primListSpan xs)
  in if n /= 0 then
       let buf0 = primStrAlloc n
           go i b = if i >= n then strToChars b
                    else go (i + 1) (primStrPoke b i (chr (fromIntegral (primPackedAt xs i))))
       in go 0 buf0
     else map (\w -> chr (fromIntegral w)) xs

encodeHex :: [Word8] -> String
encodeHex xs =
  let n = abs (primListSpan xs)
  in if n /= 0 then
       let buf0 = primStrAlloc (n * 2)
           go i b =
             if i >= n then strToChars b
             else
               let v = fromIntegral (primPackedAt xs i) :: Int
                   hi = hexDigit (shrI v 4)
                   lo = hexDigit (andI v 15)
                   b1 = primStrPoke b (i * 2) hi
                   b2 = primStrPoke b1 (i * 2 + 1) lo
               in go (i + 1) b2
       in go 0 buf0
     else
       let go [] acc = reverse acc
           go (w:ws) acc =
             let v = fromIntegral w :: Int
             in go ws (hexDigit (andI v 15) : hexDigit (shrI v 4) : acc)
       in go xs []

encodeHexStr :: String -> String
encodeHexStr = encodeHex . strToBytes

decodeHex :: String -> Either String [Word8]
decodeHex input =
  let bs = strFromChars input
      n  = strLen bs
  in if andI n 1 /= 0 then Left "Data.Hex.decodeHex: odd input length"
     else if n == 0 then Right []
     else
       let m = shrI n 1
           buf0 = primListAlloc m
           go i b =
             if i >= m then Right b
             else
               let c1 = strAt bs (i * 2)
                   c2 = strAt bs (i * 2 + 1)
               in case (fromHexChar c1, fromHexChar c2) of
                    (Just hi, Just lo) ->
                      go (i + 1) (primListPoke b i (fromIntegral (orI (shlI hi 4) lo)))
                    _ -> Left ("Data.Hex.decodeHex: invalid hex digit near offset " ++ show (i * 2))
       in go 0 buf0

decodeHexStr :: String -> Either String String
decodeHexStr s = fmap bytesToStr (decodeHex s)
