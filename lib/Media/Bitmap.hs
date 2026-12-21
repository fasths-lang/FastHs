-- Uncompressed Windows BITMAPINFOHEADER, RGB24. Decode top-down and
-- bottom-up orientations. Encoding drops alpha and emits zero padding.
module Media.Bitmap (encodeBMP, decodeBMP) where

import FastPrelude
import Graphics.Image

readLE :: Str -> Int -> Int -> Int
readLE = _primitive "fast.binaryRead"
writeLE :: Str -> Int -> Int -> Int -> Str
writeLE = _primitive "fast.binaryWrite"

stride :: Int -> Int
stride w = andI (3*w+3) (-4)

encodeBMP :: Image -> Maybe Str
encodeBMP im =
  let w = width im
      h = height im
      size = h*stride w
      row i j b =
        let start = 54+j*stride w
            zero p a = if p == stride w then a else zero (p+1) (writeLE a (start+p) 1 0)
        in if i == w then zero (3*w) b
           else let (r,g,z,_) = channels (pixel im i (h-1-j))
                    p = start+3*i
                in row (i+1) j (writeLE (writeLE b p 2 (z+g*256)) (p+2) 1 r)
      go j b = if j == h then b else go (j+1) (row 0 j b)
      header _ [] b = b
      header i (v:vs) b = header (i+4) vs (writeLE b i 4 v)
  in if size > 4294967241 then Nothing
     else let b = writeLE (primStrAlloc (size+54)) 0 2 19778
          in Just (go 0 (header 2 [size+54,0,54,40,w,h,1572865,0,size,0,0,0,0] b))

decodeBMP :: Str -> Maybe Image
decodeBMP b =
  if strLen b < 54 then Nothing
  else let u i = readLE b i 4
           w = u 18
           flipY = u 22 < 2147483648
           h = if flipY then u 22 else 4294967296-u 22
           off = u 10
           sample x y =
             let p = off+(if flipY then h-y-1 else y)*stride w+3*x
                 byte j = ord (strAt b (p+j))
             in rgba (byte 2) (byte 1) (byte 0) 255
       in if readLE b 0 2 /= 19778 || u 2 /= strLen b || off < 54 || u 14 /= 40 ||
             u 26 /= 1572865 || u 30 /= 0 || w == 0 || w > 2147483647 ||
             h == 0 || h > 2147483647 || h > quot (strLen b-off) (stride w)
          then Nothing else Just (generate w h sample)
