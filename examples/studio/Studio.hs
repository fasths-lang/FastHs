-- Run in an empty directory. Dependencies: the installed FastHs library.
module Main where
import Graphics.ThreeD
import Graphics.Image
import Graphics.Plot
import Graphics.Mesh
import Media.PNG
import Media.Bitmap
import Media.Wave
import qualified Media.Video as Video
import qualified Audio.Signal as A
import Numeric.AutoDiff (Dual(..),constant,valueAndDerivative)
import System.IO (withFile,IOMode(..))

get :: Maybe a -> a
get (Just a) = a
get Nothing = panic "studio input"

curves :: Image
curves =
  let signal x = sin (x*x)/(constant 1+constant 0.25*x*x)
      dataAt i = let x = fromIntegral i/100-4
                     (v,d) = valueAndDerivative signal x
                 in ((x,v),(x,d))
      points = map dataAt [0..800]
      samples = map (fst . dataAt) [0,50..800]
      traces = [Curve (rgba 255 180 85 255) (map snd points),
                Curve (rgba 54 224 210 255) (map fst points),
                Scatter (rgba 199 249 249 255) 3 samples]
  in get (plot 801 401 (View (-4) 4 (-2.2) 2.2) traces)

wave :: Double -> [Face]
wave t =
  let x i = (fromIntegral i-18)/9
      h i j = let r = sqrt (x i*x i+x j*x j)
              in 0.67*cos (6*r-t)/(1+0.7*r)
      p i j = apply (camera t) (V (x i) (h i j) (x j))
      color i j = palette (0.58+1.15*h i j)
      camera angle = compose (translation (V 0 0 6.5)) (compose (rotateX 0.55) (rotateY (pi/4+0.15*sin angle)))
  in map (shade (V 0.45 (-1) (-0.3))) (surface 37 37 p color)

render :: Double -> Image
render t = get (raster 480 320 382 0.5 12 (rgba 12 21 39 255) (wave t))

sound :: A.PCM
sound =
  let tone hz = get (A.tone 48000 hz 0.25 96000)
      chord = get (A.mix (tone 330) (tone 495))
      f i _ = round (fromIntegral (A.sample chord i 0)*min 1 (fromIntegral (min i (95999-i))/2400))
  in get (A.generate 48000 1 96000 f)

main :: IO ()
main = withRegion 67108864 $ do
  writeFile "derivative.png" (encodePNG curves)
  writeFile "derivative.bmp" (get (encodeBMP curves))
  writeFile "wave.png" (encodePNG (render 0))
  writeFile "chord.wav" (get (encodeWave sound))
  withFile "wave.y4m" WriteMode (\fd -> do
    hPutStr fd (get (Video.header 480 320 24 1))
    mapM_ (\i -> withRegion 16777216 (hPutStr fd (Video.frame (render (2*pi*fromIntegral i/48))))) [0..47])
