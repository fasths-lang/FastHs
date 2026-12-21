-- Hierarchical, reusable model-space triangle meshes. +Y up, +Z camera forward.
module Graphics.Scene (Node(..), scale, lookAt, flatten, cuboid, sphere, torus, cylinder) where

import FastPrelude
import Graphics.ThreeD
import Graphics.Mesh (Face(..),move)
import Graphics.Image (Color)

data Node = Group Affine [Node] | Model Affine [Face]

scale :: Vec3 -> Affine
scale (V x y z) = Affine (V x 0 0) (V 0 y 0) (V 0 0 z) (V 0 0 0)

lookAt :: Vec3 -> Vec3 -> Vec3 -> Maybe Affine
lookAt eye target up =
  case unit (minus target eye) of
    Nothing -> Nothing
    Just z -> case unit (cross up z) of
      Nothing -> Nothing
      Just x ->
        let y = cross z x
            shift a = negate (dot a eye)
        in Just (Affine x y z (V (shift x) (shift y) (shift z)))

flatten :: Affine -> [Node] -> [Face]
flatten t nodes =
  let visit (Group u children) = flatten (compose t u) children
      visit (Model u fs) = map (move (compose t u)) fs
  in concatMap visit nodes

quad :: Color -> Vec3 -> Vec3 -> Vec3 -> Vec3 -> [Face]
quad k a b c d = [Face a b c k,Face a c d k]

-- Half extents match Physics.Rigid.Box.
cuboid :: Vec3 -> Color -> [Face]
cuboid (V x y z) k =
  let face n u v =
        let p = minus (minus n u) v
            q = plus (minus n v) u
            r = plus (plus n u) v
            s = plus (minus n u) v
        in quad k p q r s ++ quad k (times (-1) s) (times (-1) r) (times (-1) q) (times (-1) p)
      a = V x 0 0
      b = V 0 y 0
      c = V 0 0 z
  in face a b c ++ face b c a ++ face c a b

angle :: Int -> Int -> Double
angle n i = 2*pi*fromIntegral (rem i n)/fromIntegral n

sphere :: Int -> Int -> Double -> Color -> [Face]
sphere slices stacks r k =
  let point i j =
        let x = angle slices i
            y = pi*(fromIntegral j/fromIntegral stacks-0.5)
            s = r*cos y
        in if j == 0 then V 0 (-r) 0 else if j == stacks then V 0 r 0
           else V (s*cos x) (r*sin y) (s*sin x)
      row i j =
        let a = point i j
            b = point i (j+1)
            c = point (i+1) (j+1)
            d = point (i+1) j
        in if j == 0 then [Face a b c k] else if j == stacks-1 then [Face a c d k]
           else quad k a b c d
  in if slices < 3 || stacks < 2 || r <= 0 then []
     else concatMap (\i -> concatMap (row i) [0..stacks-1]) [0..slices-1]

torus :: Int -> Int -> Double -> Double -> Color -> [Face]
torus slices sides radius tube k =
  let p i j = let a = angle slices i
                  b = angle sides j
                  r = radius+tube*cos b
              in V (r*cos a) (tube*sin b) (r*sin a)
      cell i j = quad k (p i j) (p i (j+1)) (p (i+1) (j+1)) (p (i+1) j)
  in if slices < 3 || sides < 3 || tube <= 0 || radius <= tube then []
     else concatMap (\i -> concatMap (cell i) [0..sides-1]) [0..slices-1]

cylinder :: Int -> Double -> Double -> Color -> [Face]
cylinder slices r half k =
  let p i y = let a = angle slices i in V (r*cos a) y (r*sin a)
      side i =
        let a = p i (-half)
            b = p i half
            c = p (i+1) half
            d = p (i+1) (-half)
        in Face (V 0 half 0) c b k : Face (V 0 (-half) 0) a d k : quad k a b c d
  in if slices < 3 || r <= 0 || half <= 0 then [] else concatMap side [0..slices-1]
