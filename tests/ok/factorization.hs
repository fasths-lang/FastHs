module Main where
import Numeric.Factorization
import qualified Numeric.LinearAlgebra as L
import qualified Data.Matrix as M
import Data.Maybe (isNothing)

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "factorization check"

get :: Maybe a -> a
get Nothing = panic "missing result"
get (Just a) = a

same :: M.Matrix -> M.Matrix -> Bool
same a b = M.rows a == M.rows b && M.columns a == M.columns b &&
  all (\(x,y) -> abs (x-y) < 1.0e-10) (zip (concat (L.toRows a)) (concat (L.toRows b)))

main :: IO ()
main = withRegion 33554432 $ do
  let matrix xs = get (L.fromRows xs)
      a = matrix [[0,3,1],[4,5,6],[8,0,1]]
      s = matrix [[1,2],[2,4]]
      b = matrix [[3,1],[1,2],[0,2]]
      (p,l,u) = get (lu a)
      (q,r) = get (qr b 1.0e-12)
  check (same (M.multiply l u) (M.generate 3 3 (\i j -> M.at a (p !! i) j)) &&
         isNothing (lu b) && isNothing (lu s))
  check (same (M.multiply q r) b && same (M.multiply (L.transpose q) q) (L.identity 2) &&
         isNothing (qr s 1.0e-12) && isNothing (qr (L.transpose b) 0))
  let inv = get (pinv s 1.0e-12)
  check (same (M.multiply (M.multiply s inv) s) s && rank s 1.0e-12 == Just 1 &&
         condition (matrix [[3,0],[0,1]]) == Just 3)
  let m = matrix [[4,2,3],[2,0,5],[3,5,6]]
      (vals,v) = get (symmetricEigen m 1.0e-14 60)
      diag = M.generate 3 3 (\i j -> if i == j then vals !! i else 0)
  check (same (M.multiply m v) (M.multiply v diag) &&
         same (M.multiply (L.transpose v) v) (L.identity 3) &&
         isNothing (symmetricEigen m 1.0e-12 0) && isNothing (symmetricEigen a 1.0e-12 10))
  check (same (get (expm (matrix [[0,-pi],[pi,0]]))) (L.scale (-1) (L.identity 2)) &&
         same (get (expm (matrix [[0,3],[0,0]]))) (matrix [[1,3],[0,1]]) && isNothing (expm b))
