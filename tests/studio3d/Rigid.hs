module Main where
import Graphics.ThreeD
import Physics.Rigid
import Data.Maybe (fromJust,isNothing)

check :: Bool -> IO ()
check x = if x then return () else panic "rigid regression"

main :: IO ()
main = withRegion 1048576 $ do
  bad <- newWorld 0
  check (isNothing bad)
  mw <- newWorld 2
  let w = fromJust mw
      ground = body (Box (V 4 0.5 4)) (V 0 (-0.5) 0) 0
      ball = body (Sphere 0.5) (V 0 3 0) 1
  skip <- putBody w 1 ball
  check (not skip)
  a <- putBody w 0 ground
  b <- putBody w 1 ball
  c <- putBody w 2 ball
  check (a && b && not c)
  x <- getBody w 1
  check (x == Just ball)
  err <- step w 0 5 (-9810)
  check (err == -2)
  mapM_ (\_ -> do
    n <- step w 120 6 (-9810)
    check (n >= 0)) [1..240]
  result <- getBody w 1
  fixed <- getBody w 0
  pairs <- candidates w
  let obj@(Body _ p@(V _ y _) _ (V _ vy _) _ _ _ _) = fromJust result
  check (abs (y-0.5) < 0.003 && abs vy < 0.001 && pairs == 1)
  check (fixed == Just ground && apply (pose obj) (V 0 0 0) == p)
  current <- getContact w 0
  outside <- getContact w 1
  let Contact i j (V _ ny _) depth impulse = fromJust current
  check (i+j == 1 && abs ny == 1 && depth > 0 && impulse > 0 && isNothing outside)
  no <- applyImpulse w 0 p (V 1 0 0)
  yes <- applyImpulse w 1 (plus p (V 0 0.5 0)) (V 2 0 0)
  kicked <- getBody w 1
  let Body _ _ _ (V vx _ _) (V _ _ wz) _ _ _ = fromJust kicked
  check (not no && yes && abs (vx-2) < 1.0e-8 && abs (wz+10) < 1.0e-8)
  invalid <- step w 0 10 0
  stale <- getContact w 0
  check (invalid == -2 && isNothing stale)
  let wall = body (Box (V 0.01 4 4)) (V 0 0 0) 0
      fast = Body (Sphere 0.1) (V (-2) 0 0) identity (V 600 0 0) (V 0 0 0) 1 0 1
  _ <- putBody w 0 wall
  _ <- putBody w 1 fast
  swept <- stepCCD w 120 10 0
  hits <- impacts w
  moved <- getBody w 1
  let Body _ (V px _ _) _ (V speed _ _) _ _ _ _ = fromJust moved
  check (swept == 1 && hits == 1 && px < -3 && speed < -599)
  _ <- putBody w 1 fast
  off <- enableCollider w 0 False
  clear <- stepCCD w 120 10 0
  on <- enableCollider w 0 True
  check (off && on && clear == 0)
  _ <- putBody w 1 fast
  _ <- stepCCD w 120 10 0
  let rod = Joint 0 1 (V 0 0 0) (V 0 0 0) 2
  ok <- putJoint w 0 rod
  gap <- putJoint w 2 rod
  check (ok && not gap)
  _ <- step w 120 10 0
  after <- getBody w 1
  let Body _ (V ax _ _) _ _ _ _ _ _ = fromJust after
  check (abs (ax+2) < 1.0e-8)
  clearJoints w
  printInt 42
