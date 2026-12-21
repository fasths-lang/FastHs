-- Rows are observations, columns are features. No implicit intercept.
module Numeric.Regression (polyfit, ridge, pca) where
import FastPrelude
import Numeric.Stable (compensatedSum,finite)
import qualified Data.Matrix as M
import qualified Data.Vector as V
import qualified Numeric.LinearAlgebra as L
import Numeric.SVD (leastSquares,svd)

-- Descending powers. Center/scale the inputs first for high degrees.
polyfit :: Int -> [Double] -> [Double] -> Maybe [Double]
polyfit degree xs ys =
  if degree < 0 || degree >= length xs || length xs /= length ys then Nothing
  else let row x = reverse (scanl (\p _ -> p*x) 1 [1..degree])
       in case L.fromRows (map row xs) of
            Nothing -> Nothing
            Just a -> leastSquares a ys 1.0e-13

-- Augmented least squares avoids forming A^T A.
ridge :: M.Matrix -> [Double] -> Double -> Maybe [Double]
ridge a y lambda =
  let m = M.rows a
      n = M.columns a
  in if lambda < 0 || not (finite lambda) || length y /= m || m == 0 || n == 0 ||
        m > maxBound-n || n > quot (quot maxBound 8) (m+n) then Nothing
     else let aug i j = if i < m then M.at a i j else if i-m == j then sqrt lambda else 0
          in leastSquares (M.generate (m+n) n aug) (y ++ replicate n 0) 1.0e-13

-- Return means, loadings (columns), scores and sample variances.
pca :: M.Matrix -> Maybe ([Double],M.Matrix,M.Matrix,[Double])
pca a =
  let m = M.rows a
      n = M.columns a
      avg j = compensatedSum (map (\i -> M.at a i j/fromIntegral m) [0..m-1])
  in if m < 2 || n == 0 then Nothing
     else let means = V.generate n avg
              centered = M.generate m n (\i j -> M.at a i j-means V.! j)
          in case svd centered 1.0e-13 100 of
               Nothing -> Nothing
               Just (u,s,vt) ->
                 let z = V.fromList s
                     scores = M.generate m (length s) (\i j -> M.at u i j*z V.! j)
                     vars = map (\x -> x*(x/fromIntegral (m-1))) s
                 in if all finite vars
                    then Just (V.toList means,L.transpose vt,scores,vars) else Nothing
