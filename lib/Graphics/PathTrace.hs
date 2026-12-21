-- Linear RGB. Camera basis vectors span half the image at unit distance.
-- Compile with native/pathtrace.c and release scratch in a per-frame region.
module Graphics.PathTrace
  ( Lens(..), Material(..), Primitive(..), Lamp(..), traceImage
  , Node(..), Shader(..), UV, Layer(..), traceMaterials ) where

import FastPrelude
import Graphics.ThreeD (Vec3(..))
import Graphics.Image (Image,fromRGBA)
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Marshal.Utils (copyPtrToStr)
import Foreign.Ptr (ptrToAddr)

foreign import ccall "hs3_frame" cFrame :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> IO Int
foreign import ccall "hs3_tone" cTone :: Int -> Int -> Int -> Int -> IO Int

data Lens = Lens Vec3 Vec3 Vec3 Vec3 Bool
data Material = Material Vec3 Double Double
data Primitive = Triangle Vec3 Vec3 Vec3 Material | Orb Vec3 Double Material
data Lamp = Lamp Vec3 Double Vec3 Double

-- Zero-based inputs must reference earlier nodes in the same shader.
data Node = RGB Vec3 | Checker Int Int Double | Noise Double | Mix Int Int Int
          | Plus Int Int | Multiply Int Int | Fresnel | Stripes Int Int Double
          | Scalar Double | Normal
-- Base, roughness, metallic and emission. The last three may be -1.
data Shader = Shader [Node] Int Int Int Int | Dielectric [Node] Int Double
type UV = (Double,Double)
-- One program is shared by all primitives in the layer. Orbs ignore the UVs.
data Layer = Plain [Primitive] | Coated Shader [(Primitive,UV,UV,UV)]

vec :: Vec3 -> [Double]
vec (V x y z) = [x,y,z]

material :: Material -> [Double]
material (Material rgb rough emission) = vec rgb ++ [rough,emission]

pack :: Primitive -> [Double]
pack (Triangle a b c m) = [0] ++ vec a ++ vec b ++ vec c ++ material m
pack (Orb center radius m) = [1] ++ vec center ++ [radius,0,0,0,0,0] ++ material m

instruction :: Node -> [Double]
instruction (RGB c) = [1,0,0,0] ++ vec c ++ [0]
instruction (Checker a b f) = [2,fromIntegral a,fromIntegral b,0,0,0,0,f]
instruction (Noise f) = [3,0,0,0,0,0,0,f]
instruction (Mix a b t) = [4,fromIntegral a,fromIntegral b,fromIntegral t,0,0,0,0]
instruction (Plus a b) = [5,fromIntegral a,fromIntegral b,0,0,0,0,0]
instruction (Multiply a b) = [6,fromIntegral a,fromIntegral b,0,0,0,0,0]
instruction Fresnel = [7,0,0,0,0,0,0,0]
instruction (Stripes a b f) = [8,fromIntegral a,fromIntegral b,0,0,0,0,f]
instruction (Scalar x) = [9,0,0,0,0,0,0,x]
instruction Normal = [10,0,0,0,0,0,0,0]

geometry :: Layer -> [Primitive]
geometry (Plain ps) = ps
geometry (Coated _ ps) = map (\(p,_,_,_) -> p) ps

program :: Layer -> [Double]
program (Plain _) = []
program (Coated (Shader nodes a b c d) _) =
  concatMap instruction nodes ++ [0,fromIntegral a,fromIntegral b,fromIntegral c,fromIntegral d,0,0,0]
program (Coated (Dielectric nodes tint ior) _) =
  concatMap instruction nodes ++ [0,fromIntegral tint,-1,-1,-1,ior,0,0]

nodeCount :: Shader -> Int
nodeCount (Shader nodes _ _ _ _) = length nodes
nodeCount (Dielectric nodes _ _) = length nodes

attributes :: Int -> [Layer] -> [Double]
attributes k [] = []
attributes k (Plain ps:xs) =
  concatMap (\_ -> [-1,0,0,0,0,0,0]) ps ++ attributes k xs
attributes k (Coated shader ps:xs) =
  let corners (_, (a,b), (c,d), (e,f)) = [fromIntegral k,a,b,c,d,e,f]
  in concatMap corners ps ++ attributes (k+1+nodeCount shader) xs

traceImage :: Int -> Int -> Int -> Int -> Lens -> Lamp -> Double -> [Primitive] -> IO (Maybe Image)
traceImage width height samples bounces lens lamp sky objects =
  traceMaterials width height samples bounces 0 lens lamp sky [Plain objects]

-- Filter levels 0 (off) to 4. The native renderer shares its graph format
-- and centre-ray guides with the browser's path tracer.
traceMaterials :: Int -> Int -> Int -> Int -> Int -> Lens -> Lamp -> Double -> [Layer] -> IO (Maybe Image)
traceMaterials width height samples bounces levels (Lens eye u v dir ortho) (Lamp pos size rgb power) sky layers =
  let objects = concatMap geometry layers
      n = length objects
      code = concatMap program layers
      ops = quot (length code) 8
      pixelCount = width*height
      start = 28+34*n
      offset = if ops == 0 then start else start+7*n+8*ops
      sizeWords = offset+(if levels == 0 then 3 else 13)*pixelCount
      invalid (Plain _) = False
      invalid (Coated shader ps) = null ps || nodeCount shader < 1 || nodeCount shader > 16 || invalidIOR shader
      invalidIOR (Dielectric _ _ ior) = not (ior>=1 && ior<=3)
      invalidIOR _ = False
      header = vec eye ++ vec u ++ vec v ++ vec dir ++ [if ortho then 1 else 0,sky] ++
               vec pos ++ [size] ++ vec rgb ++ [power,0,fromIntegral samples,fromIntegral bounces,
                                                 0,fromIntegral height,319]
      write p [] w = ()
      write p (x:xs) w =
        let _ = primPokeI64 p (f64ToBits x) w
        in write (p+8) xs w
  in if width<1 || height<1 || width>8192 || height>8192 || n<1 || n>500000 ||
        samples<1 || samples>4096 || bounces<1 || bounces>32 || levels<0 || levels>4 ||
        ops>65536 || any invalid layers then return Nothing
     else do
       block <- mallocBytes (8*sizeWords)
       let p = ptrToAddr block
       IO (write p (header ++ concatMap pack objects))
       if ops == 0 then return () else IO (write (p+8*start) (attributes 0 layers ++ code))
       ok <- cFrame p sizeWords n width height ops levels
       if ok == 0 then return Nothing
       else do
         image <- mallocBytes (pixelCount*4)
         done <- cTone (p+offset*8) pixelCount (if levels == 0 then samples else 1) (ptrToAddr image)
         if done == 0 then return Nothing
         else do
           buf <- copyPtrToStr image (pixelCount*4)
           return (fromRGBA width height buf)
