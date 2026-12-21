module Main where
import Graphics.Image
import Graphics.ThreeD
import Graphics.Draw
import Graphics.Mesh
import Data.Maybe (isNothing)

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "graphics check"

main :: IO ()
main = withRegion 16777216 $ do
  check (length (polyline 7 (map (\i -> (i,i)) [0..4096])) == 4096)
  let a = render 9 9 0 (Rect 2 2 0 0 1 : Disk 5 5 2 2 : polyline 3 [(-500000000,0),(8,0),(8,12)])
      b = draw a [Line 3 8 4 0 4,Line 2 4 2 4 5]
  check (pixel a 8 6 == 3 && pixel a 0 0 == 3 && pixel a 0 1 == 1 &&
         pixel a 5 6 == 2 && pixel b 3 8 == 4 && pixel b 2 4 == 5 && pixel a 2 4 == 0)
  let p i = V (fromIntegral i) (-2) 4
      t = compose (translation (V 4 1 2)) (compose (rotateZ 0.3) (compose (rotateY 0.9) (rotateX 0.1)))
      pts = transform t (cloud 17 p)
  check (count pts == 17 && strLen (packedXYZ pts) == 408 &&
         all (\i -> point pts i == apply t (p i)) [0..16] && count (transform t (cloud 0 p)) == 0)
  check (unit (V 0 0 0) == Nothing && cross (V 1 0 0) (V 0 1 0) == V 0 0 1)
  let tri z c = Face (V (-1) (-1) z) (V 1 (-1) z) (V 0 1 z) c
      front = shade (V 0 0 1) (move (translation (V 0 0 1)) (tri 1 42))
      back = tri 3 9
      run = raster 9 9 5 1 4 0
      center fs = case run fs of
                    Nothing -> False
                    Just im -> pixel im 4 4 == 42 && pixel im 0 0 == 0
  check (center [front,back] && center [back,front] && center [tri 0 22,front,tri 5 22])
  check (center [Face (V (-1) (-1) 0) (V 1 (-1) 2) (V 0 1 5) 42] &&
         isNothing (raster 1 1 1 0 1 0 []) && not (null (obj [front])))
