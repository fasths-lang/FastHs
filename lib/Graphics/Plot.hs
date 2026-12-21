-- Raster scientific plots. The viewport uses ordinary Cartesian axes.
-- Use a single viewport for multiple traces to preserve relative scales.
module Graphics.Plot
  ( View(..), Trace(..), plot, heatmap, surface, palette ) where

import FastPrelude
import qualified Data.Matrix as M
import Numeric.Stable (finite)
import Graphics.Image
import Graphics.Draw
import Graphics.ThreeD
import Graphics.Mesh (Face(..))

data View = View Double Double Double Double
data Trace = Curve Color [(Double,Double)] | Scatter Color Int [(Double,Double)]

plot :: Int -> Int -> View -> [Trace] -> Maybe Image
plot w h (View l r b t) traces =
  let good (x,y) = finite x && finite y && finite (x-l) && finite (t-y) &&
                   abs ((x-l)/(r-l)*fromIntegral (w-1)) <= 536870912 &&
                   abs ((t-y)/(t-b)*fromIntegral (h-1)) <= 536870912
      pos (x,y) = (round ((x-l)/(r-l)*fromIntegral (w-1)),round ((t-y)/(t-b)*fromIntegral (h-1)))
      valid (Curve _ ps) = all good ps
      valid (Scatter _ s ps) = s >= 0 && s <= 536870912 && all good ps
      shape (Curve col ps) = polyline col (map pos ps)
      shape (Scatter col s ps) = map (\p -> let (x,y) = pos p in Disk x y s col) ps
      grid = rgba 40 54 78 255
      axis = rgba 133 153 179 255
      lines i = let x = quot ((w-1)*i) 10
                    y = quot ((h-1)*i) 10
                in [Line x 0 x (h-1) grid,Line 0 y (w-1) y grid]
      axes _ =
        let xx = if b <= 0 && 0 <= t then polyline axis (map pos [(l,0),(r,0)]) else []
            yy = if l <= 0 && 0 <= r then polyline axis (map pos [(0,b),(0,t)]) else []
        in xx ++ yy
  in if w < 2 || h < 2 || w > 536870912 || h > 536870912 ||
        not (all finite [l,r,b,t,r-l,t-b]) || r <= l || t <= b || not (all valid traces)
     then Nothing
     else Just (render w h (rgba 12 21 39 255)
              (concatMap lines [0..10] ++ axes () ++ concatMap shape traces))

-- Dark blue through turquoise to pale yellow.
palette :: Double -> Color
palette z =
  if not (finite z) then 0
  else let x = min 1 (max 0 z)
           mix a b c = round (if x < 0.5 then a+2*x*(b-a) else b+(2*x-1)*(c-b))
       in rgba (mix 26 15 255) (mix 18 165 225) (mix 71 173 111) 255

heatmap :: M.Matrix -> Double -> Double -> Maybe Image
heatmap a lo hi =
  if M.rows a <= 0 || M.columns a <= 0 || not (all finite [lo,hi,hi-lo]) || hi <= lo then Nothing
  else Just (generate (M.columns a) (M.rows a) (\x y -> palette ((M.at a y x-lo)/(hi-lo))))

-- Tessellate a parameter grid. The two triangles share a diagonal.
surface :: Int -> Int -> (Int -> Int -> Vec3) -> (Int -> Int -> Color) -> [Face]
surface nx ny pointAt colorAt =
  let row j =
        let cell i =
              let p = pointAt i j
                  q = pointAt (i+1) j
                  r = pointAt (i+1) (j+1)
                  s = pointAt i (j+1)
                  c = colorAt i j
              in [Face p q r c,Face p r s c]
        in concatMap cell [0..nx-2]
  in if nx < 2 || ny < 2 then [] else concatMap row [0..ny-2]
