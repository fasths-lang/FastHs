-- RIFF/WAVE linear PCM16, mono or stereo. Require a single fmt and
-- data chunk and exact RIFF size. Unknown chunks include an even pad.
module Media.Wave (encodeWave, decodeWave) where
import FastPrelude
import Audio.Signal

get :: Str -> Int -> Int -> Int
get = _primitive "fast.binaryRead"
put :: Str -> Int -> Int -> Int -> Str
put = _primitive "fast.binaryWrite"

encodeWave :: PCM -> Maybe Str
encodeWave p =
  let n = strLen (bytes p)
      c = channels p
      block = 2*c
      r = rate p
      write b i t = primStrCopy b i t
      build b =
        let a = write (put (write b 0 "RIFF") 4 4 (n+36)) 8 "WAVEfmt "
            f = put (put (put a 16 4 16) 20 2 1) 22 2 c
            g = put (put f 24 4 r) 28 4 (r*block)
            h = put (put g 32 2 block) 34 2 16
        in write (put (write h 36 "data") 40 4 n) 44 (bytes p)
  in if n > 4294967259 then Nothing else Just (build (primStrAlloc (44+n)))

decodeWave :: Str -> Maybe PCM
decodeWave b =
  let n = strLen b
      tag i s = strEq (strSlice b i 4) s
      go i r c pos len =
        if i == n then
          if pos < 0 || c == 0 then Nothing else fromBytes r c (strSlice b pos len)
        else if i > n-8 then Nothing
        else let k = get b (i+4) 4
                 j = i+8
                 end = j+k+rem k 2
             in if end > n then Nothing
                else if tag i "fmt " then
                  if c /= 0 || (k /= 16 && k /= 18) || get b j 2 /= 1 ||
                     (k == 18 && get b (j+16) 2 /= 0) then Nothing
                  else let ch = get b (j+2) 2
                           sr = get b (j+4) 4
                       in if (ch /= 1 && ch /= 2) || get b (j+8) 4 /= sr*2*ch ||
                             get b (j+12) 2 /= 2*ch || get b (j+14) 2 /= 16
                          then Nothing else go end sr ch pos len
                else if tag i "data" then
                  if pos >= 0 || c == 0 then Nothing else go end r c j k
                else go end r c pos len
  in if n < 44 || not (tag 0 "RIFF" && tag 8 "WAVE") || get b 4 4 /= n-8
     then Nothing else go 12 0 0 (-1) 0
