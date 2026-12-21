-- Append or replace by dense index. Keep World in its allocating region.
-- Link native/rigid.c. Right-handed axes, metres, seconds, radians, y up.
module Physics.Rigid
  ( World, Shape(..), Rotation(..), Body(..), Contact(..), identity, body, newWorld
  , putBody, getBody, applyImpulse, step, stepCCD, impacts, getContact, pose, candidates
  , Joint(..), putJoint, clearJoints, enableCollider ) where

import FastPrelude
import Graphics.ThreeD (Vec3(..),Affine(..))
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Ptr (ptrToAddr)

foreign import ccall "hs3_size" cSize :: Int -> IO Int
foreign import ccall "hs3_init" cInit :: Int -> Int -> Int -> IO Int
foreign import ccall "hs3_put" cPut :: Int -> Int -> Int -> IO Int
foreign import ccall "hs3_read" cRead :: Int -> Int -> Int -> Int -> IO Int
foreign import ccall "hs3_step" cStep :: Int -> Int -> Int -> Int -> IO Int
foreign import ccall "hs3_ccd" cCCD :: Int -> Int -> Int -> Int -> IO Int
foreign import ccall "hs3_impacts" cImpacts :: Int -> IO Int
foreign import ccall "hs3_proxy" cProxy :: Int -> Int -> Int -> IO Int
foreign import ccall "hs3_joint" cJoint :: Int -> Int -> Int -> IO Int
foreign import ccall "hs3_clear_joints" cClear :: Int -> IO Int
foreign import ccall "hs3_candidates" cCandidates :: Int -> IO Int
foreign import ccall "hs3_impulse" cImpulse :: Int -> Int -> Int -> IO Int
foreign import ccall "hs3_contact" cContact :: Int -> Int -> Int -> IO Int

data World = World Int Int
data Shape = Sphere Double | Box Vec3 deriving (Eq,Show)
data Rotation = Quaternion Double Double Double Double deriving (Eq,Show)
-- Shape, centre, orientation, linear velocity, angular velocity,
-- mass (zero for a fixed body), Coulomb friction and restitution.
data Body = Body Shape Vec3 Rotation Vec3 Vec3 Double Double Double deriving (Eq,Show)
-- Body indices, unit normal from first to second, overlap and normal impulse.
data Contact = Contact Int Int Vec3 Double Double deriving (Eq,Show)
-- Body indices, local anchors and rest length. Zero length joins the anchors.
data Joint = Joint Int Int Vec3 Vec3 Double deriving (Eq,Show)

identity :: Rotation
identity = Quaternion 0 0 0 1

body :: Shape -> Vec3 -> Double -> Body
body shape p mass = Body shape p identity (V 0 0 0) (V 0 0 0) mass 0.55 0.1

newWorld :: Int -> IO (Maybe World)
newWorld capacity = do
  bytes <- cSize capacity
  if bytes <= 0 then return Nothing
  else do
    arena <- mallocBytes bytes
    tmp <- mallocBytes 160
    let addr = ptrToAddr arena
    ok <- cInit addr bytes capacity
    return (if ok == 0 then Nothing else Just (World addr (ptrToAddr tmp)))

putBody :: World -> Int -> Body -> IO Bool
putBody (World addr buf) index
        (Body shape (V x y z) (Quaternion a b c d) (V u v w) (V i j k) mass mu e) = do
  let (tag,V sx sy sz) = case shape of
        Sphere r -> (0,V r r r)
        Box h -> (1,h)
      write p [] _ = ()
      write p (t:ts) world =
        let _ = primPokeI64 p (f64ToBits t) world
        in write (p+8) ts world
  IO (write buf [tag,x,y,z,sx,sy,sz,a,b,c,d,u,v,w,i,j,k,mass,mu,e])
  ok <- cPut addr index buf
  return (ok /= 0)

getBody :: World -> Int -> IO (Maybe Body)
getBody (World addr buf) index = do
  ok <- cRead addr index 1 buf
  if ok == 0 then return Nothing
  else IO (\world ->
    let at i = f64FromBits (primPeekI64 (buf+8*i) world)
        vec i = V (at i) (at (i+1)) (at (i+2))
        shape = if at 0 == 0 then Sphere (at 4) else Box (vec 4)
        q = Quaternion (at 7) (at 8) (at 9) (at 10)
    in Just (Body shape (vec 1) q (vec 11) (vec 14) (at 17) (at 18) (at 19)))

-- Frequency, solver iterations, gravity along Y in millimetres/s^2.
-- A negative result indicates contact capacity (-1) or invalid input/state (-2).
step :: World -> Int -> Int -> Int -> IO Int
step (World addr _) = cStep addr

-- The last 'impacts' contacts are time-of-impact events. -3 means exhaustion
-- of the per-tick sweep budget. Failed ticks leave body records intact.
stepCCD :: World -> Int -> Int -> Int -> IO Int
stepCCD (World addr _) = cCCD addr

impacts :: World -> IO Int
impacts (World addr _) = cImpacts addr

-- A replacement putBody restores the collider.
enableCollider :: World -> Int -> Bool -> IO Bool
enableCollider (World addr _) index enabled = do
  ok <- cProxy addr index (if enabled then 1 else 0)
  return (ok /= 0)

putJoint :: World -> Int -> Joint -> IO Bool
putJoint (World addr buf) index (Joint a b (V x y z) (V i j k) rest) = do
  let write p [] _ = ()
      write p (t:ts) w =
        let _ = primPokeI64 p (f64ToBits t) w
        in write (p+8) ts w
  IO (write buf [fromIntegral a,fromIntegral b,x,y,z,i,j,k,rest])
  ok <- cJoint addr index buf
  return (ok /= 0)

clearJoints :: World -> IO ()
clearJoints (World addr _) = do
  _ <- cClear addr
  return ()

applyImpulse :: World -> Int -> Vec3 -> Vec3 -> IO Bool
applyImpulse (World addr buf) index (V x y z) (V a b c) = do
  let write p [] _ = ()
      write p (t:ts) w =
        let _ = primPokeI64 p (f64ToBits t) w
        in write (p+8) ts w
  IO (write buf [x,y,z,a,b,c])
  ok <- cImpulse addr index buf
  return (ok /= 0)

getContact :: World -> Int -> IO (Maybe Contact)
getContact (World addr buf) index = do
  ok <- cContact addr index buf
  if ok == 0 then return Nothing
  else IO (\w ->
    let at i = f64FromBits (primPeekI64 (buf+8*i) w)
    in Just (Contact (round (at 0)) (round (at 1)) (V (at 2) (at 3) (at 4)) (at 5) (at 6)))

candidates :: World -> IO Int
candidates (World addr _) = cCandidates addr

-- getBody returns normalized quaternions. Box dimensions are half extents.
pose :: Body -> Affine
pose (Body _ p (Quaternion x y z w) _ _ _ _ _) =
  Affine (V (1-2*(y*y+z*z)) (2*(x*y-z*w)) (2*(x*z+y*w)))
         (V (2*(x*y+z*w)) (1-2*(x*x+z*z)) (2*(y*z-x*w)))
         (V (2*(x*z-y*w)) (2*(y*z+x*w)) (1-2*(x*x+y*y))) p
