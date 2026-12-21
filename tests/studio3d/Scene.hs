module Main where
import Graphics.ThreeD
import Graphics.Mesh
import Graphics.Image
import Graphics.Scene
import Graphics.Viewport
import Data.Maybe (fromJust,isNothing)

check :: Bool -> IO ()
check x = if x then return () else panic "viewport test"

main :: IO ()
main = withRegion 33554432 $ do
  let red = rgba 245 32 5 255
      white = rgba 255 255 255 255
      green = rgba 23 245 61 255
      up = V 0 1 0
      here = V 0 0 0
      eye = V 0 0 (-4)
      view = fromJust (lookAt eye here up)
      cube = cuboid (V 1 1 1) red
      ball = sphere 16 8 1 green
      ring = torus 16 8 1 0.3 white
      cyl = cylinder 16 1 2 red
      outward (Face a b c _) = dot a (cross (minus b a) (minus c a)) > 0
  check (isNothing (lookAt here here up) && isNothing (lookAt here up up))
  check (apply view here == V 0 0 4)
  check (length cube == 12 && length ball == 224 && length ring == 256 && length cyl == 64)
  check (all outward (cube ++ ball ++ cyl) && null (sphere 2 5 1 red))
  invalid <- viewport 0 20 20
  check (isNothing invalid)
  valid <- viewport 64 64 16
  let cam = fromJust valid
      group = Group (translation (V 0 0 1)) [Model (scale (V 1 1 1)) cube]
      fs = flatten view [group]
      tri k d = Face (V (-1) (-1) d) (V 0 1 d) (V 1 (-1) d) k
      draw' = draw cam 32 0.5 12 white
  big <- draw' ball
  check (isNothing big)
  x <- draw' fs
  y <- draw' [tri red 2,tri green 1,tri white 20]
  z <- draw' [tri green 1,tri red 2,tri white 0.2]
  let center im = pixel (fromJust im) 32 32
  check (center x == red && pixel (fromJust x) 0 0 == white)
  check (center y == green && bytes (fromJust y) == bytes (fromJust z))
  bad <- draw cam 1 0 8 red []
  check (isNothing bad)
  printInt 42
