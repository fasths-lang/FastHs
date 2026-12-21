-- Time the entire raster call on an identical, already transformed face list.
-- Each sample includes clearing and producing an owned image, not PNG encoding.
module Main where
import Graphics.ThreeD
import Graphics.Scene
import Graphics.Image
import Graphics.Mesh
import Graphics.Viewport
import Data.Maybe (fromJust)
import System.Time (getMonotonicNs)

frames :: [Face]
frames =
  let view = fromJust (lookAt (V 7 5 (-11)) (V 0 1 0) (V 0 1 0))
      brick i j =
        let t = translation (V (fromIntegral i*1.02) (fromIntegral j*0.83+0.4) 1.6)
        in Model t (cuboid (V 0.5 0.4 0.45) (rgba 28 (134+13*j) 165 255))
      ball = Model (translation (V 0 1.24 (-3))) (sphere 48 24 1.2 (rgba 247 89 43 255))
      ground = Model (translation (V 0 (-0.1) 0)) (cuboid (V 6 0.1 5) (rgba 73 87 101 255))
      wall = concatMap (\j -> map (\i -> brick i j) [(-4)..4]) [0..5]
  in map (shade (V 0.4 1 (-0.6))) (flatten view (ground:ball:wall))

run :: Viewport -> [Face] -> Bool -> Int -> IO ()
run camera faces native index = withRegion 33554432 $ do
  let bg = rgba 29 32 38 255
  before <- getMonotonicNs
  img <- if native then draw camera 650 0.1 80 bg faces
         else return (raster 960 540 650 0.1 80 bg faces)
  let output = bytes (fromJust img)
  after <- getMonotonicNs
  if index == 0 then writeFile (if native then "new.rgba" else "old.rgba") output
  else do
    printInt (after-before)
    if strLen output /= 2073600 then panic "bad frame" else return ()

main :: IO ()
main = withRegion 100663296 $ do
  cam <- viewport 960 540 4096
  let c = fromJust cam
      fs = frames
  printInt (length fs)
  mapM_ (\i -> do
    run c fs (even i) i
    run c fs (odd i) i) [0..21]
