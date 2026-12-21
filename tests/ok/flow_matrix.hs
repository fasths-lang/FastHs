module Main where
import qualified Numeric.Sparse as S
import qualified Numeric.LinearAlgebra as L
import qualified Numeric.Schur as H
import qualified Data.Matrix as M
import Data.Complex

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "matrix regression"

missing :: Maybe a -> Bool
missing Nothing = True
missing _ = False

get :: Maybe a -> a
get Nothing = panic "unexpected rejection"
get (Just x) = x

close :: [Double] -> [Double] -> Bool
close a b = length a == length b && and (zipWith (\x y -> abs (x-y) <= 1.0e-10) a b)

main :: IO ()
main = withRegion 4194304 $ do
  let m = get (L.fromRows [[1,2,3],[4,5,6],[7,8,9]])
      a = get (L.fromRows [[0,-2],[2,0]])
      (q,t) = get (H.realSchur m 1.0e-14 200)
      product = M.multiply (M.multiply q t) (L.transpose q)
  check (close (concat (L.toRows product)) (concat (L.toRows m)) &&
         close (map imagPart (get (H.eigenvalues a 1.0e-14 0))) [2,-2])
  check (missing (H.hessenberg (M.generate 1 2 (\_ _ -> 1))) &&
         missing (H.realSchur m 0 12) && missing (H.eigenvalues m 1.0e-14 0) &&
         missing (H.realSchur m 1.0e-14 (-1)) && missing (H.eigenvalues m (0/0) 3) &&
         missing (H.hessenberg (M.generate 1 1 (\_ _ -> 1/0))))
  -- Eliminating the hub induces a 1-2 fill edge.
  let star = get (S.fromCSR 3 3 [0,3,5,7] [0,1,2,0,1,0,2] [4,1,1,1,3,1,2])
      factor = get (S.factorLDL star 3)
      x = get (S.solveLDL factor [9,7,7])
      y = get (S.solveLDL factor [4,1,1])
  check (S.factorNNZ factor == 6 && close x [1,2,3] && close y [1,0,0] &&
         missing (S.factorLDL star 2) && missing (S.factorLDL star (-1)) &&
         missing (S.solveLDL factor [1,2]) && missing (S.solveLDL factor [1,0/0,1]))
  let diag = get (S.fromCSR 3 3 [0,1,2,3] [0,1,2] [1,2,4])
      nonsym = get (S.fromCSR 3 3 [0,2,4,5] [0,1,1,2,2] [3,1,4,-1,5])
      indef = get (S.fromCSR 2 2 [0,2,4] [0,1,0,1] [1,2,2,1])
      singular = get (S.fromTriples 2 2 [(0,0,1)])
  check (missing (S.factorLDL nonsym 6) && missing (S.factorLDL indef 3) &&
         missing (S.factorLDL singular 3) && close (get (S.solveLDL (get (S.factorLDL diag 0)) [1,2,4])) [1,1,1])
  check (close (get (S.bicgstab nonsym [5,5,15] 1.0e-12 8)) [1,2,3] &&
         missing (S.bicgstab nonsym [5,5,15] 1.0e-12 1) &&
         missing (S.bicgstab singular [0,1] 1.0e-12 8))
  check (close (get (S.jacobiCG diag [1,4,12] 1.0e-14 1)) [1,2,3] &&
         missing (S.jacobiCG singular [1,1] 1.0e-14 10) &&
         missing (S.conjugateGradient diag [1,4,12] 1.0e-14 1) &&
         missing (S.conjugateGradient indef [1,-1] 0.01 4))
  check (close (get (S.bicgstab diag [0,0,0] 1.0e-12 0)) [0,0,0] &&
         missing (S.jacobiCG diag [1,2,3] 0 1) && missing (S.bicgstab nonsym [0/0,1,2] 0.01 3) &&
         missing (S.bicgstab diag [1] 1.0e-6 1))
  let big = get (S.jacobiCG diag [1.0e200,2.0e200,4.0e200] 1.0e190 1)
      tiny = get (S.conjugateGradient diag [1.0e-200,0,0] 1.0e-210 1)
  check (close (map (\z -> z/1.0e200) big) [1,1,1] && abs (head tiny/1.0e-200-1) < 1.0e-12)
  let band = get (S.fromCSR 3 3 [0,2,5,7] [0,1,0,1,2,1,2] [2,-1,-1,2,-1,-1,2])
      lu = get (S.factorLDL band 2)
      asym = get (S.fromCSR 2 2 [0,2,4] [0,1,0,1] [2,1,-1,2])
  check (S.factorNNZ lu == 5 && close (get (S.solveLDL lu [0,0,4])) [1,2,3] &&
         missing (S.factorLDL band 1) && missing (S.factorLDL asym 2) &&
         missing (S.solveLDL lu [0,0,1/0]) && missing (S.solveLDL lu [0,0]) &&
         close (get (S.jacobiCG band [0,0,4] 1.0e-12 4)) [1,2,3])
  -- Structural fill in the last row covers columns 0,1,2. Reverse RHS
  -- exercises both signs of the packed list span on the same factor.
  let path = get (S.fromCSR 4 4 [0,3,6,9,12] [0,1,3,0,1,2,1,2,3,0,2,3]
                    [4,-1,-1,-1,4,-1,-1,4,-1,-1,-1,4])
      profile = get (S.factorLDL path 5)
      rhs = [-2,4,6,12]
  check (S.factorNNZ profile == 9 && missing (S.factorLDL path 4) &&
         close (get (S.solveLDL profile rhs)) [1,2,3,4] &&
         close (get (S.solveLDL profile (reverse rhs))) [4,3,2,1] &&
         missing (S.solveLDL profile [1,2,3,0/0]) &&
         missing (S.solveLDL profile [1]) &&
         close (get (S.conjugateGradient path rhs 1.0e-11 6)) [1,2,3,4])
  -- A disconnected leading prefix must retain its holes in the tree.
  let holes = get (S.fromCSR 4 4 [0,2,3,4,6] [0,3,1,2,0,3] [2,1,3,4,1,2])
      sparse = get (S.factorLDL holes 1)
  check (S.factorNNZ sparse == 5 && close (get (S.solveLDL sparse [6,6,12,9])) [1,2,3,4])
