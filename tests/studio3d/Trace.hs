module Main where
import Graphics.PathTrace
import Graphics.ThreeD
import Graphics.Image (bytes,pixel,channels)
import Data.Maybe (isNothing,fromJust)
main :: IO ()
main = withRegion 1048576 $ do
  let eye = Lens (V 0 0 3) (V 0.6 0 0) (V 0 0.5 0) (V 0 0 (-1)) False
      light = Lamp (V 1 3 1) 2 (V 1 1 1) 6
      model = Orb (V 0 0 0) 1 (Material (V 1 0 0) 1 0)
      render = traceImage 32 24 3 3 eye light 0.3
      mapped = traceMaterials 32 24 3 3
      coat a = Coated (Shader [RGB (V 0 1 0),Scalar 0.1,Multiply 0 a] 2 (-1) (-1) 1)
                      [(model,(0,0),(1,0),(0,1))]
      far = Orb (V 8 0 0) 1 (Material (V 1 0 0) 1 0)
      other = Coated (Shader [Normal] 0 (-1) (-1) (-1)) [(far,(0,0),(0,0),(0,0))]
  blank <- render []
  scene <- render [model]
  raw <- mapped 0 eye light 0.3 [Plain [model]]
  bad <- mapped 1 eye light 0.3 [coat 2]
  level <- mapped 5 eye light 0.3 [coat 0]
  image <- mapped 2 eye light 0.3 [Plain [far],other,coat 0]
  let glass ior = Coated (Dielectric [RGB (V 0 1 0)] 0 ior) [(model,(0,0),(0,0),(0,0))]
  clear <- mapped 0 eye light 0.3 [glass 1]
  invalidGlass <- mapped 0 eye light 0.3 [glass 0]
  let (r,g,b,a) = channels (pixel (fromJust image) 16 12)
      (cr,cg,cb,_) = channels (pixel (fromJust clear) 16 12)
  if isNothing blank && strLen (bytes (fromJust scene)) == 3072 &&
     bytes (fromJust scene) == bytes (fromJust raw) && isNothing bad && isNothing level &&
     isNothing invalidGlass && cr == 0 && cg > 0 && cb == 0 &&
     r==0 && g>240 && b==0 && a==255 then printInt 42 else panic "trace failure"
