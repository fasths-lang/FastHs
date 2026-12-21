-- Straight, row-major RGBA8. A Color's low byte is red. Coordinates
-- start at the top left. Premultiplied buffers have a distinct type.
module Graphics.Image
  ( Image, Color, Premultiplied, width, height, rgba, channels, bytes
  , fromRGBA, generate, pixel, mapPixels, crop, resize, gray, blur
  , premultiply, over, straight, premultipliedBytes ) where

import FastPrelude
import qualified Data.Media as Native

type Color = Int
data Image = Image Int Int Str
data Premultiplied = PM Int Int Str

width :: Image -> Int
width (Image w _ _) = w
height :: Image -> Int
height (Image _ h _) = h
bytes :: Image -> Str
bytes (Image _ _ b) = b

readPixel :: Str -> Int -> Int -> Int
readPixel = _primitive "fast.binaryRead"
writePixel :: Str -> Int -> Int -> Int -> Str
writePixel = _primitive "fast.binaryWrite"

rgba :: Int -> Int -> Int -> Int -> Color
rgba r g b a =
  let byte x = min 255 (max 0 x)
  in byte r+256*byte g+65536*byte b+16777216*byte a

channels :: Color -> (Int,Int,Int,Int)
channels c =
  let at j = andI 255 (shrI c j)
  in (at 0,at 8,at 16,at 24)

extent :: Int -> Int -> Bool
extent w h = w > 0 && h > 0 && w <= 2147483647 && h <= 2147483647 &&
             h <= quot (quot maxBound 4) w

fromRGBA :: Int -> Int -> Str -> Maybe Image
fromRGBA w h buf =
  if extent w h && strLen buf == 4*w*h then Just (Image w h buf) else Nothing

generate :: Int -> Int -> (Int -> Int -> Color) -> Image
generate w h f =
  let row x y b =
        if x == w then b
        else row (x+1) y (writePixel b (4*(y*w+x)) 4 (f x y))
      go y b = if y == h then b else go (y+1) (row 0 y b)
  in if extent w h then Image w h (go 0 (primStrAlloc (w*h*4)))
     else panic "Graphics.Image.generate: invalid extent"

pixel :: Image -> Int -> Int -> Color
pixel (Image w h b) x y =
  if x < 0 || x >= w || y < 0 || y >= h then panic "Graphics.Image.pixel: out of bounds"
  else readPixel b (4*(y*w+x)) 4

mapPixels :: (Color -> Color) -> Image -> Image
mapPixels f a = generate (width a) (height a) (\x y -> f (pixel a x y))

crop :: Image -> Int -> Int -> Int -> Int -> Maybe Image
crop a x y w h =
  if not (extent w h) || x < 0 || y < 0 || x > width a-w || y > height a-h then Nothing
  else Just (generate w h (\i j -> pixel a (x+i) (y+j)))

premultiply :: Image -> Premultiplied
premultiply (Image w h buf) = case Native.premultiplyRGBA buf of
  Nothing -> panic "invalid RGBA buffer"
  Just b -> PM w h b

premultipliedBytes :: Premultiplied -> Str
premultipliedBytes (PM _ _ b) = b

over :: Premultiplied -> Premultiplied -> Maybe Premultiplied
over (PM w h a) (PM u v b) =
  if w /= u || h /= v then Nothing else fmap (PM w h) (Native.overRGBA a b)

straight :: Premultiplied -> Image
straight (PM w h b) =
  let unscale c =
        let (r,g,z,a) = channels c
            f x = quot (255*x+quot a 2) a
        in if a == 0 then 0 else rgba (f r) (f g) (f z) a
  in mapPixels unscale (Image w h b)

gray :: Image -> Image
gray = mapPixels (\c -> let (r,g,b,a) = channels c
                            l = quot (77*r+150*g+29*b+128) 256
                        in rgba l l l a)

-- Bilinear interpolation in premultiplied space, clamped pixel centers.
resize :: Image -> Int -> Int -> Maybe Image
resize a w h =
  let axis x n m =
        let t = max 0 (min (fromIntegral (n-1)) ((fromIntegral x+0.5)*fromIntegral n/fromIntegral m-0.5))
            i = floor t
        in (i,min (i+1) (n-1),t-fromIntegral i)
      sample i j =
        let (x,u,s) = axis i (width a) w
            (y,v,t) = axis j (height a) h
            p = pixel a x y
            q = pixel a u y
            r = pixel a x v
            z = pixel a u v
            alpha c = fromIntegral (shrI c 24) :: Double
            interp f = (1-t)*((1-s)*f p+s*f q)+t*((1-s)*f r+s*f z)
            weight = interp alpha
            channel k = round (interp (\c -> alpha c*fromIntegral (andI 255 (shrI c k)))/weight)
        in if weight < 0.5 then 0 else rgba (channel 0) (channel 8) (channel 16) (round weight)
  in if not (extent w h) then Nothing
     else if w == width a && h == height a then Just a
     else Just (generate w h sample)

-- Separable binomial filter with replicated boundary samples.
blur :: Image -> Image
blur a =
  let PM w h b = premultiply a
      pass dx dy src =
        let at i j = pixel src (min (w-1) (max 0 i)) (min (h-1) (max 0 j))
            f i j =
              let x = at (i-dx) (j-dy)
                  y = at i j
                  z = at (i+dx) (j+dy)
                  ch k = let c p = andI 255 (shrI p k)
                         in quot (c x+2*c y+c z+2) 4
              in rgba (ch 0) (ch 8) (ch 16) (ch 24)
        in generate w h f
      filtered = pass 0 1 (pass 1 0 (Image w h b))
  in straight (PM w h (bytes filtered))
