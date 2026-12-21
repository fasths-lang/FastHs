-- Fixed-width comparisons on a borrowed Str. The least significant bit
-- corresponds to offset i, even when the slice is not aligned.
module Data.ByteScan (mask32, trailingZeros, leadingZeros, population, validUTF8, decodeUTF8) where

-- Compare (byte & mask) == (value & mask) in each lane. Uses the low
-- eight bits of value and mask. Requires 32 accessible bytes at offset i.
mask32 :: Str -> Int -> Int -> Int -> Int
mask32 = primMask32

-- Both zero counts return 64 when the argument is zero.
trailingZeros :: Int -> Int
trailingZeros = primTrailingZeros

leadingZeros :: Int -> Int
leadingZeros = primLeadingZeros

population :: Int -> Int
population = primPopCount


-- RFC 3629. Each iteration begins at a code point boundary. For a full
-- block the lead masks predict all continuation positions at once.
validUTF8 :: Str -> Bool
validUTF8 s =
  let n = strLen s
      byte i = ord (strAt s i)
      cont i = andI (byte i) 192 == 128
      second b i =
        i < n && (b /= 224 || byte i >= 160) && (b /= 237 || byte i < 160) &&
                 (b /= 240 || byte i >= 144) && (b /= 244 || byte i < 144)
      special i m =
        if m == 0 then True
        else let j = i + trailingZeros m
             in second (byte j) (j + 1) && special i (andI m (m - 1))
      tail i =
        if i >= n then True
        else let b = byte i
             in if b < 128 then tail (i + 1)
                else if b < 194 || b > 244 then False
                else if b < 224 then i + 1 < n && cont (i + 1) && tail (i + 2)
                else if b < 240 then i + 2 < n && second b (i + 1) &&
                     cont (i + 1) && cont (i + 2) && tail (i + 3)
                else i + 3 < n && second b (i + 1) && cont (i + 1) &&
                     cont (i + 2) && cont (i + 3) && tail (i + 4)
      go i =
        if n - i < 32 then tail i
        else if mask32 s i 128 128 == 0 then go (i + 32)
        else
          let m v k = mask32 s i v k
              c = m 128 192
              a = m 192 224
              b = m 224 240
              d = m 240 248
              bad = orI (m 192 254) (orI (m 248 248) (orI (m 246 254) (m 245 255)))
              rare = orI (orI (m 224 255) (m 237 255)) (orI (m 240 255) (m 244 255))
              needed = orI (shlI (orI a (orI b d)) 1)
                           (orI (shlI (orI b d) 2) (shlI d 3))
              -- Re-read the last lead if its continuation crosses blocks.
              step = if shrI needed 32 == 0 then 32
                     else if andI d 536870912 /= 0 then 29
                     else if andI (orI b d) 1073741824 /= 0 then 30
                     else 31
          in bad == 0 && andI needed 4294967295 == c && special i rare && go (i + step)
  in go 0

-- The ordinary strToChars retains its permissive semantics. This entry
-- point never hands malformed bytes to the decoder.
decodeUTF8 :: Str -> Maybe String
decodeUTF8 s = if validUTF8 s then Just (strToChars s) else Nothing
