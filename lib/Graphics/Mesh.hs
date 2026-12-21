-- Camera at the origin looking along +z, y points up. Opaque depth
-- test at pixel centers. Clip triangles against both z planes first.
module Graphics.Mesh (Face(..), move, shade, raster, obj) where

import FastPrelude
import Numeric.Stable (finite)
import Graphics.ThreeD
import Graphics.Image

data Face = Face Vec3 Vec3 Vec3 Color

move :: Affine -> Face -> Face
move t (Face a b c k) = Face (apply t a) (apply t b) (apply t c) k

shade :: Vec3 -> Face -> Face
shade light f@(Face a b c k) =
  case (unit light,unit (cross (minus b a) (minus c a))) of
    (Just l,Just n) ->
      let t = 0.15+0.85*max 0 (dot n l)
          ch x = round (fromIntegral x*t)
          (r,g,z,q) = channels k
      in Face a b c (rgba (ch r) (ch g) (ch z) q)
    _ -> f

clip :: Bool -> Double -> [Vec3] -> [Vec3]
clip _ _ [] = []
clip low z ps =
  let step _ [] = []
      step a@(V x y u) (b@(V r s v):bs) =
        let ok d = if low then d >= z else d <= z
            t = (z-u)/(v-u)
            more = step b bs
            rest = if ok v then b:more else more
        in if ok u == ok v then rest
           else V ((1-t)*x+t*r) ((1-t)*y+t*s) z:rest
  in step (last ps) ps

store :: Str -> Int -> Int -> Int -> Str
store = _primitive "fast.binaryWrite"

raster :: Int -> Int -> Double -> Double -> Double -> Color -> [Face] -> Maybe Image
raster w h focal near far bg faces =
  let n = w*h
      initZ i b = if i == n then b else initZ (i+1) (primListPoke b i (0 :: Double))
      project (V x y z) =
        (fromIntegral w/2+focal*(x/z),fromIntegral h/2-focal*(y/z),1/z)
      triangle (ax,ay,az) (bx,by,bz) (cx,cy,cz) k old =
        let det = (by-cy)*(ax-cx)+(cx-bx)*(ay-cy)
            lo m a b c = floor (max 0 (min (fromIntegral m) (min a (min b c))))
            hi m a b c = ceiling (max 0 (min (fromIntegral m) (max a (max b c))))
            x0 = lo w ax bx cx
            y0 = lo h ay by cy
            x1 = hi w ax bx cx
            y1 = hi h ay by cy
            scan i j zbuf buf =
              if j >= y1 then (zbuf,buf)
              else if i >= x1 then scan x0 (j+1) zbuf buf
              else let x = fromIntegral i+0.5-cx
                       y = fromIntegral j+0.5-cy
                       u = ((by-cy)*x+(cx-bx)*y)/det
                       v = ((cy-ay)*x+(ax-cx)*y)/det
                       r = 1-u-v
                       d = u*az+v*bz+r*cz
                       p = j*w+i
                   in if u >= 0 && v >= 0 && r >= 0 && d > primPackedAt zbuf p then
                        scan (i+1) j (primListPoke zbuf p d) (store buf (4*p) 4 k)
                      else scan (i+1) j zbuf buf
        in if det == 0 || not (finite det) then old
           else scan x0 y0 (fst old) (snd old)
      paint acc (Face a b c k) =
        let fan p (q:r:rest) state = fan p (r:rest) (triangle p q r k state)
            fan _ _ state = state
        in case map project (clip False far (clip True near [a,b,c])) of
             [] -> acc
             p:ps -> fan p ps acc
      clear i b = if i == n then b else clear (i+1) (store b (i*4) 4 bg)
      valid (V x y z) = finite x && finite y && finite z
  in if w <= 0 || h <= 0 || w > 2147483647 || h > 2147483647 ||
        h > quot (quot maxBound 8) w || not (focal > 0 && near > 0 && far > near) ||
        not (finite focal && finite far && finite (1/near)) ||
        not (all (\(Face a b c _) -> valid a && valid b && valid c) faces)
     then Nothing
     else let start = (initZ 0 (primListAlloc n),clear 0 (primStrAlloc (4*n)))
          in fromRGBA w h (snd (foldl paint start faces))

-- Geometry only, Wavefront relative indices refer to the last 3 vertices.
obj :: [Face] -> String
obj faces =
  let v (V x y z) = "v " ++ show x ++ " " ++ show y ++ " " ++ show z ++ "\n"
      f (Face a b c _) = v a ++ v b ++ v c ++ "f -3 -2 -1\n"
  in concatMap f faces
