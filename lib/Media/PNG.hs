-- RGBA8 encoder, filter None and stored DEFLATE blocks. Keeps arbitrary
-- binary data in Str and never expands the image to linked characters.
module Media.PNG (encodePNG) where

import FastPrelude
import Graphics.Image
import Data.Binary (encode,putWord32BE)

be :: Int -> Str
be x = encode 4 (putWord32BE (fromIntegral x))

crc :: Str -> Int
crc b =
  let entry c j = if j == 8 then c else
        entry (xorI (shrI c 1) (if andI c 1 == 1 then 3988292384 else 0)) (j+1)
      make i t = if i == 256 then t else make (i+1) (primListPoke t i (entry i 0))
      table = make 0 (primListAlloc 256)
      go i c =
        if i == strLen b then xorI c 4294967295
        else let j = andI (xorI c (ord (strAt b i))) 255
             in go (i+1) (xorI (shrI c 8) (primPackedAt table j))
  in go 0 4294967295

chunk :: Str -> Str -> Str
chunk name b =
  let body = strAppend name b
  in strConcat [be (strLen b),body,be (crc body)]

adler :: Str -> Int
adler b =
  let go i a c =
        if i == strLen b then 65536*rem c 65521+rem a 65521
        else let x = a+ord (strAt b i)
             in if andI i 4095 == 4095 then go (i+1) (rem x 65521) (rem (c+x) 65521)
                else go (i+1) x (c+x)
  in go 0 1 0

store :: Str -> Int -> Int -> Int -> Str
store = _primitive "fast.binaryWrite"

zlib :: Str -> Str
zlib b =
  let n = strLen b
      go i j buf =
        if i == n then store buf j (-4) (adler b)
        else let l = min 65535 (n-i)
                 a = store buf j 1 (if i+l == n then 1 else 0)
                 q = store (store a (j+1) 2 l) (j+3) 2 (65535-l)
             in go (i+l) (j+5+l) (primStrCopy q (j+5) (strSlice b i l))
      len = 6+n+5*quot (n+65534) 65535
  in go 0 2 (store (primStrAlloc len) 0 (-2) 30721)

encodePNG :: Image -> Str
encodePNG im =
  let w = width im
      h = height im
      pitch = w*4
      rows i b =
        if i == h then b
        else let j = i*(pitch+1)
                 a = store b j 1 0
             in rows (i+1) (primStrCopy a (j+1) (strSlice (bytes im) (i*pitch) pitch))
      header = strConcat [be w,be h,strFromChars (map chr [8,6,0,0,0])]
      signature = strAppend (be 2303741511) (be 218765834)
      segments b i parts =
        if i == strLen b then reverse parts
        else let k = min 16777216 (strLen b-i)
             in segments b (i+k) (chunk "IDAT" (strSlice b i k):parts)
  in if h > quot (quot maxBound 2) (pitch+1) then panic "PNG image too large"
     else let z = zlib (rows 0 (primStrAlloc ((pitch+1)*h)))
          in strConcat ([signature,chunk "IHDR" header] ++ segments z 0 [] ++ [chunk "IEND" ""])
