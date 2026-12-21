-- Thin SVD. The optional native initializer uses the Gram matrix only to
-- propose a basis. Both paths test column correlations on the original data.
module Numeric.SVD (svd, leastSquares) where

import FastPrelude
import Data.List (sortBy)
import qualified Data.Vector as V
import qualified Data.Matrix as M
import qualified Numeric.LinearAlgebra as L
import Numeric.Stable

-- Scaled sum of squares, including tiny and large columns.
sizeOf :: [Double] -> Int -> Int -> Double
sizeOf xs m j =
  let go i s z =
        if i == m then s*sqrt z
        else let x = abs (primPackedAt xs (j*m+i))
             in if x == 0 then go (i+1) s z
                else if x > s then let q = s/x in go (i+1) x (1+z*q*q)
                else let q = x/s in go (i+1) s (z+q*q)
      square i a b =
        if i+1 < m then
          let x = primPackedAt xs (j*m+i)
              y = primPackedAt xs (j*m+i+1)
          in square (i+2) (a+x*x) (b+y*y)
        else if i < m then let x = primPackedAt xs (j*m+i) in a+b+x*x else a+b
      z = square 0 0 0
  in if z > 1.0e-280 && finite z then sqrt z else go 0 0 0

turn :: Int -> Int -> Int -> Double -> Double -> [Double] -> [Double]
turn m p q c s buf =
  let go i b =
        if i == m then b
        else let x = primPackedAt b (p*m+i)
                 y = primPackedAt b (q*m+i)
                 b1 = primListPoke b (p*m+i) (c*x-s*y)
             in go (i+1) (primListPoke b1 (q*m+i) (s*x+c*y))
  in go 0 buf

-- Complete a zero column with the coordinate having the largest
-- projection onto the complement. Reorthogonalize in two passes.
complete :: Int -> Int -> [Double] -> [Double]
complete m j basis =
  let best i k v =
        if i == m then k
        else let weight t z =
                   if t == j then z
                   else let x = primPackedAt basis (t*m+i) in weight (t+1) (z+x*x)
                 w = weight 0 0
             in if w < v then best (i+1) i w else best (i+1) k v
      axis = best 0 0 2
      seed i b = if i == m then b
                 else seed (i+1) (primListPoke b (j*m+i) (if i == axis then 1 else 0))
      project t b =
        if t == j then b
        else let dot i z = if i == m then z
                           else dot (i+1) (z+primPackedAt b (t*m+i)*primPackedAt b (j*m+i))
                 a = dot 0 0
                 sub i w = if i == m then w
                           else let x = primPackedAt w (j*m+i)-a*primPackedAt w (t*m+i)
                                in sub (i+1) (primListPoke w (j*m+i) x)
             in project (t+1) (sub 0 b)
  in project 0 (project 0 (seed 0 basis))

finish :: Int -> Int -> [Double] -> [Double] -> Maybe (M.Matrix,[Double],M.Matrix)
finish m n a v =
  let pairs = map (\j -> (sizeOf a m j,j)) [0..n-1]
      sorted = sortBy (\(x,_) (y,_) -> compare y x) pairs
      order = V.fromList sorted
      build j buf =
        if j == n then
          let u = M.generate m n (\i k -> primPackedAt buf (k*m+i))
              vt = M.generate n n (\i k -> primPackedAt v (snd (order V.! i)*n+k))
          in Just (u,map fst sorted,vt)
        else let (s,p) = order V.! j
                 b = if s == 0 then complete m j buf else buf
                 len = if s == 0 then sizeOf b m j else s
                 put i w =
                   if i == m then w
                   else let x = if s == 0 then primPackedAt w (j*m+i) else primPackedAt a (p*m+i)
                        in put (i+1) (primListPoke w (j*m+i) (x/len))
             in if len <= 0 || not (finite len) then Nothing else build (j+1) (put 0 b)
  in build 0 (primListAlloc (m*n))

tall :: M.Matrix -> Double -> Int -> Maybe (M.Matrix,[Double],M.Matrix)
tall input tol sweeps =
  let m = M.rows input
      n = M.columns input
      go k p q rotated a v =
        if p+1 >= n then
          if not rotated then finish m n a v
          else if k == 0 then Nothing else go (k-1) 0 1 False a v
        else if q == n then go k (p+1) (p+2) rotated a v
        else let x = sizeOf a m p
                 y = sizeOf a m q
                 dot i z = if i == m then z
                           else dot (i+1) (z+(primPackedAt a (p*m+i)/x)*(primPackedAt a (q*m+i)/y))
             in if not (finite x && finite y) then Nothing
                else if x == 0 || y == 0 then go k p (q+1) rotated a v
                else let corr = dot 0 0
                     in if abs corr <= tol then go k p (q+1) rotated a v
                        else if k == 0 || not (finite corr) then Nothing
                        else let hi = max x y
                                 u = x/hi
                                 w = y/hi
                                 d = (w-u)*(w+u)
                                 g = 2*corr*(u*w)
                                 r = hypot d g
                                 t = g/(if d < 0 then d-r else d+r)
                                 c = 1/sqrt (1+t*t)
                                 s = t*c
                             in if t == 0 || not (finite t) then Nothing
                                else go k p (q+1) True (turn m p q c s a) (turn n p q c s v)
  in case M.jacobiColumns input tol sweeps of
       Just (at,vt) -> finishColumns at vt
       Nothing ->
         let start = V.toList (V.generate (m*n) (\i -> M.at input (rem i m) (quot i m)))
             eye = V.toList (V.generate (n*n) (\i -> if rem i n == quot i n then 1.0 else 0.0))
         in if all finite start then go sweeps 0 1 False start eye else Nothing

-- The native path has already checked every squared norm against
-- [1e-100,1e100]. Normalize and permute directly from the two views.
finishColumns :: M.Matrix -> M.Matrix -> Maybe (M.Matrix,[Double],M.Matrix)
finishColumns at vt =
  let m = M.columns at
      n = M.rows at
      norm j =
        let go i x y =
              if i+1 < m then
                let a = M.at at j i
                    b = M.at at j (i+1)
                in go (i+2) (x+a*a) (y+b*b)
              else if i < m then let a = M.at at j i in x+y+a*a else x+y
        in sqrt (go 0 0 0)
      pairs = sortBy (\(x,_) (y,_) -> compare y x) (map (\j -> (norm j,j)) [0..n-1])
      order = V.fromList pairs
      u = M.generate m n (\i j -> let (s,p) = order V.! j in M.at at p i/s)
      v = M.generate n n (\i j -> M.at vt (snd (order V.! i)) j)
  in Just (u,map fst pairs,v)

-- Return U, singular values in descending order and V transpose.
-- The tolerance bounds the absolute normalized column correlation.
svd :: M.Matrix -> Double -> Int -> Maybe (M.Matrix,[Double],M.Matrix)
svd a tol sweeps =
  if tol <= 0 || tol >= 1 || not (finite tol) || sweeps < 0 || M.rows a == 0 || M.columns a == 0
  then Nothing
  else if M.rows a >= M.columns a then tall a tol sweeps
  else case tall (L.transpose a) tol sweeps of
    Nothing -> Nothing
    Just (u,s,vt) -> Just (L.transpose vt,s,L.transpose u)

-- Minimum-norm solution after truncation at rcond * sigma_max.
leastSquares :: M.Matrix -> [Double] -> Double -> Maybe [Double]
leastSquares a b rcond =
  if rcond < 0 || rcond >= 1 || not (finite rcond && all finite b) || M.rows a /= length b
  then Nothing
  else case svd a 1.0e-13 80 of
    Nothing -> Nothing
    Just (u,s,vt) -> case L.matVec (L.transpose u) b of
      Nothing -> Nothing
      Just rhs -> let threshold = rcond*head s
                  in L.matVec (L.transpose vt) (zipWith (\x y -> if y <= threshold then 0 else x/y) rhs s)
