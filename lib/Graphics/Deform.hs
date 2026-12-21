-- Link native/deform.c. Use a per-frame region for the transfer buffers.
module Graphics.Deform
  ( Bone(..), Weighted(..), skin, Particle(..), Constraint(..), softStep
  , Quad(..), subdivide, solveIK, Ball(..), coupledStep
  , ColliderBox(..), surfaceStep, ColliderMesh(..), meshStep ) where

import FastPrelude
import Graphics.ThreeD (Vec3(..))
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Ptr (ptrToAddr)

foreign import ccall "hs3_soft" cSoft :: Int -> Int -> Int -> Int -> Int -> Int -> IO Int
foreign import ccall "hs3_skin" cSkin :: Int -> Int -> Int -> Int -> IO Int
foreign import ccall "hs3_subdiv" cSubdiv :: Int -> Int -> Int -> Int -> Int -> IO Int
foreign import ccall "hs3_ik" cIK :: Int -> Int -> Int -> Int -> IO Int
foreign import ccall "hs3_couple" cCouple :: Int -> Int -> Int -> Int -> Int -> Int -> IO Int
foreign import ccall "hs3_surface" cSurface :: Int -> Int -> Int -> Int -> Int -> Int -> IO Int
foreign import ccall "hs3_mesh_step" cMeshStep :: Int -> Int -> Int -> Int -> Int -> Int -> IO Int

-- Parent (-1 for a root), bind-space pivot, local quaternion XYZ and W.
data Bone = Bone Int Vec3 Vec3 Double
data Weighted = Weighted Vec3 [(Int,Double)]
data Particle = Particle Vec3 Vec3 Double deriving (Eq,Show)
-- Predicted sphere centre, velocity, inverse mass and radius.
data Ball = Ball Vec3 Vec3 Double Double deriving (Eq,Show)
-- Centre, velocity, inverse mass, half extents, quaternion vector and W, spin.
data ColliderBox = ColliderBox Vec3 Vec3 Double Vec3 Vec3 Double Vec3 deriving (Eq,Show)
-- Predicted body, previous centre and quaternion, friction, local triangles.
-- An empty triangle list selects the original oriented box.
data ColliderMesh = ColliderMesh ColliderBox Vec3 Vec3 Double Double [(Vec3,Vec3,Vec3)]
data Quad = Quad Int Int Int Int deriving (Eq,Show)
-- Target length or signed volume, then compliance.
data Constraint = Link Int Int Double Double | Volume Int Int Int Int Double Double

xyz :: Vec3 -> [Double]
xyz (V x y z) = [x,y,z]

write :: Int -> [Double] -> IO ()
write addr xs =
  let loop _ [] _ = ()
      loop p (x:rest) w =
        let _ = primPokeI64 p (f64ToBits x) w
        in loop (p+8) rest w
  in IO (loop addr xs)

vec :: Int -> World -> Vec3
vec p w =
  let at i = f64FromBits (primPeekI64 (p+i) w)
  in V (at 0) (at 8) (at 16)

skin :: [Bone] -> [Weighted] -> IO (Maybe [Vec3])
skin bones points =
  let nb = length bones
      np = length points
      size = 16*nb+14*np
      bone (Bone parent p q s) = [fromIntegral parent] ++ xyz p ++ xyz q ++ [s] ++ replicate 8 0
      row (Weighted p ws) =
        let pad = take 4 (ws ++ replicate 4 (0,0))
        in xyz p ++ map (\(i,_) -> fromIntegral i) pad ++ map snd pad ++ [0,0,0]
      bad (Weighted _ ws) = null ws || length ws > 4
  in if nb<1 || nb>4096 || np<1 || np>1000000 || any bad points then return Nothing
     else do
       buf <- mallocBytes (size*8)
       let p = ptrToAddr buf
       write p (concatMap bone bones ++ concatMap row points)
       ok <- cSkin p size nb np
       if ok == 0 then return Nothing
       else do
         result <- mapM (\i -> IO (vec (p+8*(nb*16+14*i+11)))) [0..np-1]
         return (Just result)

readParticle :: Int -> IO Particle
readParticle a = IO (\w ->
  Particle (vec a w) (vec (a+24) w) (f64FromBits (primPeekI64 (a+48) w)))

readBall :: Int -> IO Ball
readBall a = IO (\w ->
  Ball (vec a w) (vec (a+24) w) (f64FromBits (primPeekI64 (a+48) w))
    (f64FromBits (primPeekI64 (a+56) w)))

solveIK :: Int -> Vec3 -> [Vec3] -> IO (Maybe [Vec3])
solveIK iterations target joints =
  let n = length joints
      size = 3+7*n
  in if n<2 || n>4096 then return Nothing
     else do
       buf <- mallocBytes (size*8)
       let p = ptrToAddr buf
       write p (xyz target ++ concatMap (\v -> xyz v ++ [0,0,0,0]) joints)
       ok <- cIK p size n iterations
       if ok == 0 then return Nothing
       else do
         result <- mapM (\i -> IO (vec (p+8*(7+7*i)))) [0..n-1]
         return (Just result)

encodeParticle :: Particle -> [Double]
encodeParticle (Particle pos v inv) = xyz pos ++ xyz v ++ [inv,0,0,0]

encodeConstraint :: Constraint -> [Double]
encodeConstraint (Link i j len alpha) = [fromIntegral i,fromIntegral j,-1,-1,len,alpha,0]
encodeConstraint (Volume i j k l vol alpha) =
  [fromIntegral i,fromIntegral j,fromIntegral k,fromIntegral l,vol,alpha,0]

-- Integrate particles and project against already advanced rigid spheres.
-- The sixth argument is the self-contact diameter, zero disables it.
coupledStep :: Int -> Int -> Double -> Double -> Double -> Double
            -> [Particle] -> [Constraint] -> [Ball] -> IO (Maybe ([Particle],[Ball]))
coupledStep hz iterations gy keep floorY diameter ps links balls =
  let n = length ps
      m = length links
      k = length balls
      size = 7+16*n+7*m+11*k
      sphere (Ball pos v inv r) = xyz pos ++ xyz v ++ [inv,r,0,0,0]
  in if n<1 || n>100000 || m>600000 || k>16384 then return Nothing
     else do
       buf <- mallocBytes (size*8)
       let p = ptrToAddr buf
           q = p+8*(7+10*n+7*m)
       write p ([gy,keep,floorY,fromIntegral k,diameter,0,0] ++ concatMap encodeParticle ps ++
                concatMap encodeConstraint links ++ concatMap sphere balls)
       ok <- cCouple p size n m hz iterations
       if ok == 0 then return Nothing
       else do
         result <- mapM (\i -> readParticle (p+8*(7+10*i))) [0..n-1]
         bodies <- mapM (\i -> readBall (q+88*i)) [0..k-1]
         return (Just (result,bodies))

readCollider :: Int -> IO ColliderBox
readCollider p = IO (\w ->
  ColliderBox (vec p w) (vec (p+24) w) (f64FromBits (primPeekI64 (p+48) w))
              (vec (p+56) w) (vec (p+80) w) (f64FromBits (primPeekI64 (p+104) w)) (vec (p+112) w))

-- Triangle indices refer to particles. Zero diameter disables self contacts.
surfaceStep :: Int -> Int -> Double -> Double -> Double -> Double
            -> [Particle] -> [Constraint] -> [Ball] -> [ColliderBox] -> [(Int,Int,Int)]
            -> IO (Maybe ([Particle],[Ball],[ColliderBox]))
surfaceStep hz iterations gy keep floorY diameter ps links balls boxes tris =
  let plain b = ColliderMesh b (V 0 0 0) (V 0 0 0) 1 0 []
  in meshStep hz iterations gy keep floorY diameter ps links balls (map plain boxes) tris

meshStep :: Int -> Int -> Double -> Double -> Double -> Double
         -> [Particle] -> [Constraint] -> [Ball] -> [ColliderMesh] -> [(Int,Int,Int)]
         -> IO (Maybe ([Particle],[Ball],[ColliderBox]))
meshStep hz iterations gy keep floorY diameter ps links balls bodies tris =
  let n = length ps
      m = length links
      k = length balls
      b = length bodies
      t = length tris
      count (ColliderMesh _ _ _ _ _ fs) = length fs
      total = sum (map count bodies)
      base = 7+16*n+7*m+11*k+27*b+10*t
      size = if total == 0 then base else base+9*b+26*total
      sphere (Ball pos v inv r) = xyz pos ++ xyz v ++ [inv,r,0,0,0]
      obb (ColliderMesh (ColliderBox pos v inv h q w s) _ _ _ _ _) =
        xyz pos ++ xyz v ++ [inv] ++ xyz h ++ xyz q ++ [w] ++ xyz s ++ replicate 10 0
      prior (ColliderMesh _ pos q w mu fs) = [fromIntegral (length fs)] ++ xyz pos ++ xyz q ++ [w,mu]
      local (u,v,w) = xyz u ++ xyz v ++ xyz w
      geometry (ColliderMesh _ _ _ _ _ fs) = concatMap local fs ++ replicate (17*length fs) 0
      face (i,j,l) = map fromIntegral [i,j,l]
  in if n<1 || n>100000 || m>600000 || k>16384 || b>16384 || t>200000 || total>500000 then return Nothing
     else do
       buf <- mallocBytes (size*8)
       let p = ptrToAddr buf
           q = p+8*(7+10*n+7*m)
           boxBase = q+88*k
       write p ([gy,keep,floorY,fromIntegral k,diameter,fromIntegral t,fromIntegral b] ++
                concatMap encodeParticle ps ++ concatMap encodeConstraint links ++
                concatMap sphere balls ++ concatMap obb bodies ++ concatMap face tris)
       if total == 0 then return ()
       else write (p+8*base) (concatMap prior bodies ++ concatMap geometry bodies)
       ok <- if total == 0 then cSurface p size n m hz iterations else cMeshStep p size n m hz iterations
       if ok == 0 then return Nothing
       else do
         result <- mapM (\i -> readParticle (p+8*(7+10*i))) [0..n-1]
         spheres <- mapM (\i -> readBall (q+88*i)) [0..k-1]
         bodies <- mapM (\i -> readCollider (boxBase+216*i)) [0..b-1]
         return (Just (result,spheres,bodies))

-- Hz, iterations, gravity, velocity retention, floor, sphere centre and radius.
softStep :: Int -> Int -> Double -> Double -> Double -> Vec3 -> Double
         -> [Particle] -> [Constraint] -> IO (Maybe [Particle])
softStep hz iterations gy keep floorY center radius particles constraints =
  let n = length particles
      m = length constraints
      size = 7+10*n+7*m
  in if n<1 || n>100000 || m>600000 then return Nothing
     else do
       buf <- mallocBytes (size*8)
       let p = ptrToAddr buf
       write p ([gy,keep,floorY] ++ xyz center ++ [radius] ++
                concatMap encodeParticle particles ++ concatMap encodeConstraint constraints)
       ok <- cSoft p size n m hz iterations
       if ok == 0 then return Nothing
       else do
         result <- mapM (\i -> readParticle (p+8*(7+10*i))) [0..n-1]
         return (Just result)

readQuad :: Int -> IO Quad
readQuad p = IO (\w ->
  let at i = round (f64FromBits (primPeekI64 (p+i) w))
  in Quad (at 0) (at 8) (at 16) (at 24))

-- One level. True selects Catmull-Clark, False keeps old vertices in place.
subdivide :: Bool -> [Vec3] -> [Quad] -> IO (Maybe ([Vec3],[Quad]))
subdivide curved points faces =
  let n = length points
      m = length faces
      words = 11*n+55*m
      face (Quad a b c d) = map fromIntegral [a,b,c,d]
  in if n<4 || n>1000000 || m<1 || m>500000 then return Nothing
     else do
       buf <- mallocBytes (words*8)
       let p = ptrToAddr buf
           o = p+8*(3*n+4*m)
           q = o+24*(n+5*m)
       write p (concatMap xyz points ++ concatMap face faces)
       k <- cSubdiv p words n m (if curved then 1 else 0)
       if k == 0 then return Nothing
       else do
         vs <- mapM (\i -> IO (vec (o+24*i))) [0..k-1]
         qs <- mapM (\i -> readQuad (q+32*i)) [0..4*m-1]
         return (Just (vs,qs))
