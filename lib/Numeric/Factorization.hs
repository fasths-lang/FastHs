-- Real dense factorizations. Relative thresholds are caller-supplied.
module Numeric.Factorization
  ( lu, qr, rank, pinv, condition, symmetricEigen, expm ) where

import FastPrelude
import Data.List (sortBy)
import qualified Data.Vector as V
import qualified Data.Matrix as M
import qualified Numeric.LinearAlgebra as L
import Numeric.SVD (svd)
import Numeric.Stable (finite,checked,hypot,norm2)

valid :: M.Matrix -> Bool
valid a =
  let go i j = if i == M.rows a then True else if j == M.columns a then go (i+1) 0
               else finite (M.at a i j) && go i (j+1)
  in M.rows a > 0 && M.columns a > 0 && go 0 0

-- Partial pivoting. The first result permutes rows of A so A[p,:] = L*U.
lu :: M.Matrix -> Maybe ([Int],M.Matrix,M.Matrix)
lu a
  | M.rows a /= M.columns a || not (valid a) = Nothing
  | otherwise =
  let n = M.rows a
      at b i j = primPackedAt b (i*n+j)
      put b i j x = primListPoke b (i*n+j) x
      swap b i j =
        let x = primPackedAt b i
            y = primPackedAt b j
        in primListPoke (primListPoke b i y) j x
      step k perm b =
        if k == n then
          let l = M.generate n n (\i j -> if i == j then 1 else if i > j then at b i j else 0)
              u = M.generate n n (\i j -> if i <= j then at b i j else 0)
          in if valid l && valid u then Just (perm,l,u) else Nothing
        else let best i p = if i == n then p
                            else best (i+1) (if abs (at b i k) > abs (at b p k) then i else p)
                 p = best (k+1) k
                 exchange j x = if j == n || p == k then x
                                else exchange (j+1) (swap x (k*n+j) (p*n+j))
                 sub i x =
                   if i == n then x
                   else let m = at x i k/at x k k
                            row j y = if j == n then y
                                      else row (j+1) (put y i j (at y i j-m*at y k j))
                        in sub (i+1) (row (k+1) (put x i k m))
             in if at b p k == 0 then Nothing
                else step (k+1) (swap perm k p) (sub (k+1) (exchange 0 b))
      initA i x = if i == n*n then x else initA (i+1) (primListPoke x i (M.at a (quot i n) (rem i n)))
      indices i x = if i == n then x else indices (i+1) (primListPoke x i i)
  in step 0 (indices 0 (primListAlloc n)) (initA 0 (primListAlloc (n*n)))

-- Thin QR by two passes of modified Gram-Schmidt. Reject dependent
-- columns relative to their original norm. Require at least as many rows.
qr :: M.Matrix -> Double -> Maybe (M.Matrix,M.Matrix)
qr a tol
  | M.rows a < M.columns a || not (valid a && finite tol) || tol < 0 || tol >= 1 = Nothing
  | otherwise =
  let m = M.rows a
      n = M.columns a
      col j = map (\i -> M.at a i j) [0..m-1]
      sweep [] u cs = (u,reverse cs)
      sweep (q:qs) u cs =
        let r = sum (zipWith (*) q u)
        in sweep qs (zipWith (\x y -> x-r*y) u q) (r:cs)
      go j qs rs =
        if j == n then
          case (L.fromRows qs,L.fromRows (reverse rs)) of
            (Just q,Just r) -> if valid q && valid r then Just (L.transpose q,L.transpose r) else Nothing
            _ -> Nothing
        else let x = col j
                 (v,c) = sweep qs x []
                 (u,d) = sweep qs v []
                 z = norm2 u
                 r = zipWith (+) c d ++ (z:replicate (n-j-1) 0)
             in if not (finite z) || z <= tol*norm2 x then Nothing
                else go (j+1) (qs ++ [map (/z) u]) (r:rs)
  in go 0 [] []

rank :: M.Matrix -> Double -> Maybe Int
rank a tol =
  if not (finite tol) || tol < 0 || tol >= 1 then Nothing
  else case svd a 1.0e-13 100 of
    Nothing -> Nothing
    Just (_,s,_) -> Just (length (filter (> tol*head s) s))

pinv :: M.Matrix -> Double -> Maybe M.Matrix
pinv a tol =
  if not (finite tol) || tol < 0 || tol >= 1 then Nothing
  else case svd a 1.0e-13 100 of
    Nothing -> Nothing
    Just (u,s,vt) ->
      let v = V.fromList s
          t = tol*head s
          f i j = let d = v V.! j in if d <= t then 0 else M.at vt j i/d
          z = M.multiply (M.generate (M.columns vt) (length s) f) (L.transpose u)
      in if valid z then Just z else Nothing

condition :: M.Matrix -> Maybe Double
condition a =
  case svd a 1.0e-13 100 of
    Nothing -> Nothing
    Just (_,s,_) -> checked (head s/last s)

-- Cyclic Jacobi similarity transforms. Eigenvectors are columns, sorted
-- by ascending eigenvalue. Work in a scaled copy and update both halves.
symmetricEigen :: M.Matrix -> Double -> Int -> Maybe ([Double],M.Matrix)
symmetricEigen a tol limit
  | M.rows a /= M.columns a || not (valid a && finite tol) ||
    tol <= 0 || tol >= 1 || limit < 0 = Nothing
  | otherwise =
  let n = M.rows a
      at b i j = primPackedAt b (i*n+j)
      put b i j x = primListPoke b (i*n+j) x
      mirror b i j x = put (put b i j x) j i x
      check i j scale =
        if i == n then Just scale
        else if j > i then check (i+1) 0 scale
        else if M.at a i j /= M.at a j i then Nothing
        else check i (j+1) (max scale (abs (M.at a i j)))
      fill i scale b v =
        if i == n*n then (b,v)
        else let x = M.at a (quot i n) (rem i n)
             in fill (i+1) scale (primListPoke b i (if scale == 0 then 0 else x/scale))
                    (primListPoke v i (if rem i (n+1) == 0 then 1 else 0))
      turn p q b v =
        let x = at b p p
            y = at b q q
            z = at b p q
            d = (y-x)*0.5
            t = if d >= 0 then z/(d+hypot d z) else z/(d-hypot d z)
            c = 1/sqrt (1+t*t)
            s = t*c
            go i m u =
              if i == n then (mirror (put (put m p p (x-t*z)) q q (y+t*z)) p q 0,u)
              else let r = at m i p
                       w = at m i q
                       l = at u i p
                       h = at u i q
                       next = if i == p || i == q then m
                              else mirror (mirror m i p (c*r-s*w)) i q (s*r+c*w)
                   in go (i+1) next (put (put u i p (c*l-s*h)) i q (s*l+c*h))
        in go 0 b v
      finish scale b v =
        let pairs = sortBy (\(x,_) (y,_) -> compare x y) (map (\i -> (at b i i*scale,i)) [0..n-1])
            order = V.fromList (map snd pairs)
            vals = map fst pairs
        in if all finite vals then Just (vals,M.generate n n (\i j -> at v i (order V.! j))) else Nothing
      sweep scale left i j changed b v =
        if i == n then
          if changed then sweep scale (left-1) 0 1 False b v else finish scale b v
        else if j >= n then sweep scale left (i+1) (i+2) changed b v
        else if abs (at b i j) <= tol then sweep scale left i (j+1) changed b v
        else if left == 0 then Nothing
        else let (m,u) = turn i j b v in sweep scale left i (j+1) True m u
  in case check 0 0 0 of
       Nothing -> Nothing
       Just s -> let (b,v) = fill 0 s (primListAlloc (n*n)) (primListAlloc (n*n))
                 in sweep s limit 0 1 False b v

-- Scaling and squaring with degree-18 Taylor on ||A||_inf <= 1/2.
expm :: M.Matrix -> Maybe M.Matrix
expm a
  | M.rows a /= M.columns a || not (valid a) = Nothing
  | otherwise =
  let n = M.rows a
      norm = maximum (map (sum . map abs) (L.toRows a))
      halve x k s = if x <= 0.5 then (k,s) else halve (x/2) (k+1) (s/2)
      eye = L.identity n
      square k v = if not (valid v) then Nothing
                   else if k == 0 then Just v else square (k-1) (M.multiply v v)
      go k b j v = if j == 0 then square k v
                   else case L.add eye (L.scale (1/fromIntegral j) (M.multiply b v)) of
                     Nothing -> Nothing
                     Just z -> go k b (j-1) z
  in if not (finite norm) then Nothing
     else let (k,s) = halve norm 0 1 in go k (L.scale s a) 18 eye
