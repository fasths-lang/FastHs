module Main where
import Graphics.ThreeD
import Graphics.Deform
import Data.Maybe (fromJust,isNothing)

main :: IO ()
main = withRegion 1048576 $ do
  let zero = V 0 0 0
      p = V 2 0 0
      root = Bone (-1) zero zero 1
      tip = Bone 0 (V 1 0 0) (V 0 0 1) 0
      vertex = Weighted p [(0,1),(1,3)]
  s <- skin [root,tip] [vertex]
  bad <- skin [tip] [vertex]
  let base = Particle zero zero 0
      end = Particle p zero 1
      step = softStep 120 6 0 1 (-2) zero 0 [base,end]
  a <- step [Link 0 1 1 0]
  b <- step [Volume 0 0 0 0 1 0]
  t <- subdivide True [zero,p,V 2 2 0,V 0 2 0] [Quad 0 1 2 3]
  let (vs,faces) = fromJust t
  ik <- solveIK 32 (V 0 5 0) [zero,V 1 0 0,V 2 0 0]
  c <- coupledStep 120 8 0 1 (-1) 0 [Particle zero zero 1] [] [Ball (V 0.25 0 0) zero 1 0.5]
  let (ps,bs) = fromJust c
  let box = ColliderBox zero zero 1 (V 1 0.5 1) zero 1 zero
      contact = surfaceStep 120 4 0 1 (-2) 0 [Particle (V 0 0.25 0) zero 1] [] [] [box]
  hit <- contact []
  invalid <- contact [(0,0,1)]
  let floorMesh = ColliderMesh box zero zero 1 0 [(V (-2) 0 (-2),V 2 0 (-2),V 0 0 2)]
  mesh <- meshStep 120 1 0 1 (-5) 0 [Particle (V 0 1 0) (V 0 (-240) 0) 1] [] [] [floorMesh] []
  let (caught,_,_) = fromJust mesh
  let (projected,_,boxes) = fromJust hit
  if fromJust s == [V 0.5 0 0] && isNothing bad && isNothing b &&
     caught == [Particle (V 0 (-0.5) 0) (V 0 (-180) 0) 1] &&
     isNothing invalid && projected == [Particle (V 0 0.375 0) (V 0 15 0) 1] &&
     boxes == [ColliderBox (V 0 (-0.125) 0) (V 0 (-15) 0) 1 (V 1 0.5 1) zero 1 zero] &&
     fromJust ik == [zero,V 0 1 0,V 0 2 0] &&
     ps == [Particle (V (-0.125) 0 0) (V (-15) 0 0) 1] &&
     bs == [Ball (V 0.375 0 0) (V 15 0 0) 1 0.5] &&
     length vs == 9 && head vs == V 0.25 0.25 0 && length faces == 4 &&
     fromJust a == [base,Particle (V 1 0 0) (V (-120) 0 0) 1]
    then printInt 42 else panic "deformation regression"
