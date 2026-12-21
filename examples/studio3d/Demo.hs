-- A native FastHs simulation and offline renderer. Run in an empty directory.
module Main where
import Physics.Rigid
import Graphics.ThreeD
import Graphics.Scene
import Graphics.Mesh
import Graphics.Image
import Graphics.Viewport
import Media.PNG (encodePNG)
import Data.Maybe (fromJust)

ground :: Body
ground = body (Box (V 6 0.1 5)) (V 0 (-0.1) 0) 0

shot :: Body
shot = Body (Sphere 1.15) (V 0 1.16 (-3.25)) identity
            (V 0 3 14) (V 0 0 0) 34 0.38 0.28

brick :: Int -> Body
brick i =
  let x = (fromIntegral (rem i 8)-3.5)*1.065
      y = 0.402+fromIntegral (quot i 8)*0.806
  in body (Box (V 0.526 0.4 0.46)) (V x y 1.63) 1.28

model :: World -> Int -> IO Node
model w i = do
  item <- getBody w i
  let b@(Body shape _ _ _ _ _ _ _) = fromJust item
      color = if i == 0 then rgba 64 78 95 255
              else if i >= 42 then rgba 232 234 217 255
              else rgba 49 (139+quot i 8*14) 165 255
      fs = case shape of
        Box h -> cuboid h color
        Sphere r -> sphere 48 24 r (rgba 250 87 32 255)
  return (Model (pose b) fs)

main :: IO ()
main = withRegion 201326592 $ do
  mw <- newWorld 50
  vp <- viewport 960 540 4096
  let world = fromJust mw
      view = fromJust (lookAt (V 7 6 (-12)) (V 0 1.3 0) (V 0 1 0))
      append i b = do
        ok <- putBody world i b
        if ok then return () else panic "invalid body"
  append 0 ground
  append 1 shot
  mapM_ (\i -> append (i+2) (brick i)) [0..47]
  mapM_ (\_ -> do
    n <- step world 120 10 (-9810)
    if n < 0 then panic "simulation failed" else return ()) [1..56]
  models <- mapM (model world) [0..49]
  let faces = flatten view models
      lit = map (shade (V 0.24 0.51 (-1))) faces
  result <- draw (fromJust vp) 650 0.1 100 (rgba 29 32 38 255) lit
  writeFile "impact.png" (encodePNG (fromJust result))
  writeFile "impact.obj" (strFromChars (obj (flatten (translation (V 0 0 0)) models)))
