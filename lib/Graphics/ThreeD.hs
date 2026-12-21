-- Affine transforms on column vectors. Plane-major packed point clouds.
module Graphics.ThreeD
  ( Vec3(..), plus, minus, times, dot, cross, unit, Affine(..), translation
  , rotateX, rotateY, rotateZ, compose, apply, Cloud, cloud, point, count
  , transform, packedXYZ, matrixBytes ) where

import FastPrelude
import Numeric.Stable (norm2,finite)
import qualified Data.Media as N

data Vec3 = V Double Double Double deriving (Eq,Show)
data Affine = Affine Vec3 Vec3 Vec3 Vec3
data Cloud = Cloud Int Str

plus :: Vec3 -> Vec3 -> Vec3
plus (V a b c) (V x y z) = V (a+x) (b+y) (c+z)
minus :: Vec3 -> Vec3 -> Vec3
minus (V a b c) (V x y z) = V (a-x) (b-y) (c-z)
times :: Double -> Vec3 -> Vec3
times k (V x y z) = V (k*x) (k*y) (k*z)
dot :: Vec3 -> Vec3 -> Double
dot (V a b c) (V x y z) = a*x+b*y+c*z
cross :: Vec3 -> Vec3 -> Vec3
cross (V a b c) (V x y z) = V (b*z-c*y) (c*x-a*z) (a*y-b*x)
unit :: Vec3 -> Maybe Vec3
unit (V x y z) =
  let n = norm2 [x,y,z]
  in if n > 0 && finite n then Just (V (x/n) (y/n) (z/n)) else Nothing

translation :: Vec3 -> Affine
translation = Affine (V 1 0 0) (V 0 1 0) (V 0 0 1)
rotateX :: Double -> Affine
rotateX t = let s = sin t
                c = cos t
            in Affine (V 1 0 0) (V 0 c (-s)) (V 0 s c) (V 0 0 0)
rotateY :: Double -> Affine
rotateY t = let s = sin t
                c = cos t
            in Affine (V c 0 s) (V 0 1 0) (V (-s) 0 c) (V 0 0 0)
rotateZ :: Double -> Affine
rotateZ t = let s = sin t
                c = cos t
            in Affine (V c (-s) 0) (V s c 0) (V 0 0 1) (V 0 0 0)

apply :: Affine -> Vec3 -> Vec3
apply (Affine a b c t) x = plus (V (dot a x) (dot b x) (dot c x)) t

compose :: Affine -> Affine -> Affine
compose f@(Affine a b c _) (Affine u v w t) =
  let row (V i j k) = plus (plus (times i u) (times j v)) (times k w)
  in Affine (row a) (row b) (row c) (apply f t)

put :: Str -> Int -> Int -> Int -> Str
put = _primitive "fast.binaryWrite"
get :: Str -> Int -> Int -> Int
get = _primitive "fast.binaryRead"

cloud :: Int -> (Int -> Vec3) -> Cloud
cloud n f =
  let go i b =
        if i == n then Cloud n b
        else let V x y z = f i
                 write a j v = put a (8*j) 8 (f64ToBits v)
             in go (i+1) (write (write (write b i x) (i+n) y) (i+2*n) z)
  in if n < 0 || n > quot maxBound 24 then panic "invalid cloud extent"
     else go 0 (primStrAlloc (24*n))

point :: Cloud -> Int -> Vec3
point (Cloud n b) i =
  let at j = f64FromBits (get b (8*j) 8)
  in if i < 0 || i >= n then panic "cloud index out of bounds"
     else V (at i) (at (i+n)) (at (i+2*n))

count :: Cloud -> Int
count (Cloud n _) = n

packedXYZ :: Cloud -> Str
packedXYZ (Cloud _ b) = b

matrixBytes :: Affine -> Str
matrixBytes (Affine (V a b c) (V d e f) (V g h i) (V x y z)) =
  let go _ [] buf = buf
      go j (v:vs) buf = go (j+8) vs (put buf j 8 (f64ToBits v))
  in go 0 [a,b,c,x,d,e,f,y,g,h,i,z] (primStrAlloc 96)

transform :: Affine -> Cloud -> Cloud
transform t (Cloud n b) =
  case N.affineXYZ b (matrixBytes t) of
    Nothing -> panic "invalid internal cloud extent"
    Just out -> Cloud n out
