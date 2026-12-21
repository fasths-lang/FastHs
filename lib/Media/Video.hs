-- Progressive YUV4MPEG2, planar 8-bit 4:4:4 BT.601 limited range.
-- Emit a header once, then one frame per region. Alpha is ignored.
module Media.Video (header, frame, video) where
import FastPrelude
import Graphics.Image

header :: Int -> Int -> Int -> Int -> Maybe Str
header w h fps den =
  if any (\n -> n < 1 || n > 2147483647) [w,h,fps,den] then Nothing
  else Just (strConcat ["YUV4MPEG2 W",showInt w," H",showInt h," F",showInt fps,
                        ":",showInt den," Ip A1:1 C444 XCOLORRANGE=LIMITED\n"])

frame :: Image -> Str
frame im =
  let w = width im
      n = w*height im
      go i buf =
        if i == n then buf
        else let (r,g,b,_) = channels (pixel im (rem i w) (quot i w))
                 put a p base x = primStrPoke a (6+p) (chr (base+div (x+128) 256))
                 y = put buf i 16 (66*r+129*g+25*b)
                 u = put y (n+i) 128 (112*b-38*r-74*g)
             in go (i+1) (put u (2*n+i) 128 (112*r-94*g-18*b))
  in go 0 (primStrCopy (primStrAlloc (6+3*n)) 0 "FRAME\n")

video :: Int -> Int -> [Image] -> Maybe Str
video _ _ [] = Nothing
video fps den images@(im:_) =
  if not (all (\a -> width a == width im && height a == height im) images) then Nothing
  else fmap (\h -> strConcat (h:map frame images)) (header (width im) (height im) fps den)
