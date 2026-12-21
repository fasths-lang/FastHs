module Data.Base64
  ( encodeBase64
  , encodeBase64Bytes
  , encodeBase64Str
  , decodeBase64
  , decodeBase64Bytes
  , decodeBase64Str
  , encodeBase64Url
  , decodeBase64Url
  ) where

import FastPrelude
import Data.Word

stdAlpha :: Str
stdAlpha = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

urlAlpha :: Str
urlAlpha = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"

toPackedBytes :: [Word8] -> ([Word8], Int)
toPackedBytes xs =
  let n = abs (primListSpan xs)
  in if n /= 0 then (xs, n)
     else
       let m = length xs
       in if m == 0 then ([], 0)
          else
            let buf0 = primListAlloc m
                go _ [] b = (b, m)
                go i (w:ws) b = go (i + 1) ws (primListPoke b i w)
            in go 0 xs buf0

-- Only call on fresh buffers. Negative widths select big-endian stores.
-- The runtime checks both the write range and the destination region.
store :: Str -> Int -> Int -> Int -> Str
store = _primitive "fast.binaryWrite"

encodeBytes :: Str -> Bool -> Int -> (Int -> Int) -> Str
encodeBytes alpha pad n byte =
  let triples = quot n 3
      remain = rem n 3
      extra = if remain == 0 then 0 else if pad then 4 else remain + 1
      outLen = if triples > quot (maxBound - extra) 4 then panic "Base64 output too large"
               else triples * 4 + extra
      symbol x = ord (strAt alpha (andI x 63))
      quad i =
        let w = orI (shlI (byte i) 16) (orI (shlI (byte (i+1)) 8) (byte (i+2)))
            a = orI (shlI (symbol (shrI w 18)) 24) (shlI (symbol (shrI w 12)) 16)
            b = orI (shlI (symbol (shrI w 6)) 8) (symbol w)
        in orI a b
      go i j buf
        | n-i >= 6 = go (i+6) (j+8) (store buf j (-8) (orI (shlI (quad i) 32) (quad (i+3))))
        | n-i >= 3 = go (i+3) (j+4) (store buf j (-4) (quad i))
        | i == n = buf
        | otherwise =
            let x = byte i
                y = if remain == 2 then byte (i+1) else 0
                a = primStrPoke buf j (chr (symbol (shrI x 2)))
                b = primStrPoke a (j+1) (chr (symbol (orI (shlI x 4) (shrI y 4))))
                c = if remain == 2 then primStrPoke b (j+2) (chr (symbol (shlI y 2)))
                    else if pad then primStrPoke b (j+2) '=' else b
            in if pad then primStrPoke c (j+3) '=' else c
  in if n == 0 then "" else go 0 0 (primStrAlloc outLen)

-- Str here denotes arbitrary bytes, including NUL and non-UTF-8 octets.
encodeBase64Bytes :: Str -> Str
encodeBase64Bytes = compactBase64 0

compactBase64 :: Int -> Str -> Str
compactBase64 = _primitive "fast.base64"

encodeWith :: Str -> Bool -> [Word8] -> String
encodeWith alpha pad xs0 =
  let (xs,n) = toPackedBytes xs0
  in strToChars (encodeBytes alpha pad n (\i -> fromIntegral (primPackedAt xs i)))

encodeBase64 :: [Word8] -> String
encodeBase64 = encodeWith stdAlpha True

encodeBase64Str :: String -> String
encodeBase64Str = strToChars . encodeBase64Bytes . strFromChars

encodeBase64Url :: [Word8] -> String
encodeBase64Url = encodeWith urlAlpha False

decodeClean :: Bool -> Str -> Either String Str
decodeClean url input =
  let strip i = if i > 0 && strAt input (i-1) == '=' then strip (i-1) else i
      n = strip (strLen input)
  in if n == 0 then Right ""
     else if rem n 4 == 1 then Left "Data.Base64: invalid base64 length"
     else let result = compactBase64 (if url then 2 else 1) (strSlice input 0 n)
          in if strLen result == 0 then Left "Data.Base64: invalid base64 character"
             else Right result

-- Preserve the existing MIME whitespace, optional padding and URL rules.
-- Compact input never needs to be copied or filtered.
decodeBytes :: Bool -> Str -> Either String Str
decodeBytes url input =
  case decodeClean url input of
    Right s -> Right s
    Left msg ->
      let n = strLen input
          clean i j buf =
            if i == n then decodeClean url (strSlice buf 0 j)
            else let c = strAt input i
                 in if isSpace c then clean (i+1) j buf
                    else clean (i+1) (j+1) (primStrPoke buf j c)
          find i =
            if i == n then Left msg
            else if isSpace (strAt input i) then clean 0 0 (primStrAlloc n)
            else find (i+1)
      in find 0

decodeBase64Bytes :: Str -> Either String Str
decodeBase64Bytes = decodeBytes False

decodeWith :: Bool -> String -> Either String [Word8]
decodeWith url text =
  case decodeBytes url (strFromChars text) of
    Left msg -> Left msg
    Right s ->
      let n = strLen s
          go i buf = if i == n then buf else
                       go (i+1) (primListPoke buf i (fromIntegral (ord (strAt s i))))
      in Right (if n == 0 then [] else go 0 (primListAlloc n))

decodeBase64 :: String -> Either String [Word8]
decodeBase64 = decodeWith False

decodeBase64Str :: String -> Either String String
decodeBase64Str s = fmap strToChars (decodeBase64Bytes (strFromChars s))

decodeBase64Url :: String -> Either String [Word8]
decodeBase64Url = decodeWith True
