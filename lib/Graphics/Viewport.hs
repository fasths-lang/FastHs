-- Reusable CPU viewport. Link native/viewport.c. Allocate the viewport in
-- an outer region and render images in a shorter-lived frame region.
module Graphics.Viewport (Viewport, viewport, draw) where

import FastPrelude
import Graphics.ThreeD (Vec3(..))
import Graphics.Mesh (Face(..))
import Graphics.Image (Image,Color,fromRGBA)
import Foreign.Ptr (Ptr,ptrToAddr)
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Marshal.Utils (copyPtrToStr)
import Numeric.Stable (finite)

foreign import ccall "hs3_raster" rasterC :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> IO Int

data Viewport = Viewport Int Int Int Int Int Int (Ptr Int)

viewport :: Int -> Int -> Int -> IO (Maybe Viewport)
viewport w h capacity =
  if w < 1 || h < 1 || w > 16384 || h > 16384 || capacity < 1 || capacity > 10000000
  then return Nothing
  else do
    faces <- mallocBytes (80*capacity)
    camera <- mallocBytes 32
    depth <- mallocBytes (w*h*8)
    pixels <- mallocBytes (w*h*4)
    return (Just (Viewport w h capacity (ptrToAddr faces) (ptrToAddr camera)
                           (ptrToAddr depth) pixels))

put :: Int -> Double -> World -> ()
put p x w = primPokeI64 p (f64ToBits x) w

store :: Int -> Vec3 -> World -> ()
store p (V x y z) w =
  let _ = put p x w
      _ = put (p+8) y w
  in put (p+16) z w

draw :: Viewport -> Double -> Double -> Double -> Color -> [Face] -> IO (Maybe Image)
draw (Viewport w h capacity base camera depth pixels) focal near far bg faces =
  let pack i [] _ = i
      pack i (Face a b c color:xs) state =
        if i >= capacity then -1
        else let p = base+80*i
                 _ = store p a state
                 _ = store (p+24) b state
                 _ = store (p+48) c state
                 _ = primPokeI64 (p+72) color state
             in pack (i+1) xs state
      setup state =
        let _ = put camera focal state
            _ = put (camera+8) near state
            _ = put (camera+16) far state
        in primPokeI64 (camera+24) bg state
  in if not (finite focal && finite near && finite far) then return Nothing
     else do
       IO setup
       n <- IO (pack 0 faces)
       if n < 0 then return Nothing
       else do
         ok <- rasterC base n camera depth (ptrToAddr pixels) w h
         if ok == 0 then return Nothing
         else do
           buf <- copyPtrToStr pixels (4*w*h)
           return (fromRGBA w h buf)
