-- Real nonsymmetric eigensystems. One private packed workspace holds H
-- followed by Q^T. Eigenvalues alone omit both the Q updates and the copy out.
module Numeric.Schur (hessenberg, realSchur, eigenvalues) where

import FastPrelude
import qualified Data.Matrix as M
import Data.Complex (Complex((:+)))
import Numeric.Stable (finite,hypot)

entry :: [Double] -> Int -> Int -> Int -> Double
entry w n i j = primPackedAt w (i*n+j)

-- G = [c s; -s c]. Apply G H G^T and Q G^T. The omitted part of
-- each row is exactly zero. Columns must include previously split rows.
rotatePair :: [Double] -> Int -> Int -> Int -> Int -> Double -> Double -> [Double]
rotatePair w n i first lastRow x y =
  if y == 0 then w
  else let r = hypot x y
           c = x/r
           s = y/r
           rotate b j k =
             let a = primPackedAt b j
                 d = primPackedAt b k
             in primListPoke (primListPoke b j (c*a+s*d)) k (c*d-s*a)
           rows b j end = if j == end then b else rows (rotate b j (j+n)) (j+1) end
           cols b j = if j >= lastRow*n then b else cols (rotate b j (j+1)) (j+n)
           h = cols (rows w (i*n+first) ((i+1)*n)) i
       in if length w == n*n then h else rows h ((n+i)*n) ((n+i+1)*n)

reduce :: M.Matrix -> Bool -> Maybe [Double]
reduce a vectors =
  let n = M.rows a
      count = if vectors then 2*n*n else n*n
      initH i j w =
        if i == n then Just w
        else if j == n then initH (i+1) 0 w
        else let x = M.at a i j
                 t = primListPoke w (i*n+j) x
                 z = if vectors then primListPoke t (n*n+i*n+j) (if i == j then 1 else 0) else t
             in if finite x then initH i (j+1) z else Nothing
      lower w j i =
        if j+2 >= n then w
        else if i <= j+1 then lower w (j+1) (n-1)
        else let v = rotatePair w n (i-1) j n (entry w n (i-1) j) (entry w n i j)
             in lower (primListPoke v (i*n+j) 0) j (i-1)
  in if n <= 0 || M.columns a /= n || n > quot (quot maxBound 16) n then Nothing
     else case initH 0 0 (primListAlloc count) of
       Nothing -> Nothing
       Just w -> Just (lower w 0 (n-1))

-- A two-sided small-subdiagonal test. A tiny lower entry opposite
-- a large upper entry can still determine the spectrum of a 2x2 block.
splitAtRow :: [Double] -> Int -> Int -> Double -> Bool
splitAtRow w n i eps =
  let a = entry w n (i-1) (i-1)
      d = entry w n i i
      c = abs (entry w n i (i-1))
      b = abs (entry w n (i-1) i)
      ab = max b c
      ba = min b c
      aa = max (abs d) (abs (a-d))
      bb = min (abs d) (abs (a-d))
      scale = max aa ab
  in c == 0 || (c <= eps*abs a+eps*abs d && ba*(ab/scale) <= eps*bb*(aa/scale))

-- Similarity on an isolated pair. For real roots rotate one eigenvector
-- onto e1. For a conjugate pair give the two diagonals a common mean.
finishPair :: [Double] -> Int -> Int -> [Double]
finishPair w n i =
  let j = i+1
      a = entry w n i i
      b = entry w n i j
      c = entry w n j i
      d = entry w n j j
      h = a*0.5-d*0.5
      g = sqrt (abs b)*sqrt (abs c)
      same = (b >= 0) == (c >= 0)
      diff x y = if x == 0 then 0 else sqrt (x-y)*sqrt x*sqrt (1+y/x)
  in if same || abs h >= g then
       let r = if same then hypot h g else diff (abs h) g
           x = if h < 0 then h-r else h+r
           v = rotatePair w n i i (j+1) x c
       in primListPoke v (j*n+i) 0
     else if h == 0 then w
     else let k = b*0.5+c*0.5
              u = hypot h k
              t = negate h/(if k >= 0 then k+u else k-u)
              v = rotatePair w n i i (j+1) 1 t
              mean = a*0.5+d*0.5
          in primListPoke (primListPoke v (i*n+i) mean) (j*n+j) mean

-- Implicit Francis double shift, using two adjacent plane rotations per
-- step. Scale the polynomial locally. No shifts are subtracted from H.
sweep :: [Double] -> Int -> Int -> Int -> Int -> [Double]
sweep w n lo hi age =
  let h i j = entry w n i j
      a = h (hi-1) (hi-1)
      b = h (hi-1) hi
      c = h hi (hi-1)
      d = h hi hi
      u = h lo lo
      v = h lo (lo+1)
      y = h (lo+1) lo
      z = h (lo+1) (lo+1)
      f = h (lo+2) (lo+1)
      scale = max (max (max (abs a) (abs b)) (max (abs c) (abs d)))
                  (max (abs f) (max (max (abs u) (abs v)) (max (abs y) (abs z))))
      exceptional = age > 0 && rem age 10 == 0
      shift = d/scale + (if rem age 20 == 0 then -0.75 else 0.75)*abs (c/scale)
      s = if exceptional then shift else a/scale
      t = if exceptional then shift else d/scale
      x0 = (u/scale-s)*(u/scale-t)+(v/scale)*(y/scale) -
           (if exceptional then 0 else (b/scale)*(c/scale))
      y0 = (y/scale)*(u/scale+z/scale-s-t)
      z0 = (y/scale)*(f/scale)
      chase buf k =
        if k == hi then buf
        else let first = if k == lo then lo else k-1
                 x1 = if k == lo then x0 else entry buf n k first
                 y1 = if k == lo then y0 else entry buf n (k+1) first
                 z1 = if k == lo then z0 else if k+2 > hi then 0 else entry buf n (k+2) first
                 -- Below the moving bulge, both columns are zero.
                 bottom = min (hi+1) (k+4)
                 left = rotatePair buf n (k+1) first bottom y1 z1
                 r = if z1 == 0 then y1 else hypot y1 z1
                 right = rotatePair left n k first bottom x1 r
                 p = if k == lo then right else primListPoke right ((k+1)*n+first) 0
                 q = if k == lo || k+2 > hi then p else primListPoke p ((k+2)*n+first) 0
             in chase q (k+1)
  in chase w lo

iterateQR :: M.Matrix -> Bool -> Double -> Int -> Maybe [Double]
iterateQR a vectors eps limit =
  let n = M.rows a
      scan w i = if i == 0 || splitAtRow w n i eps then i else scan w (i-1)
      go w hi left age =
        if hi <= 0 then Just w
        else let lo = scan w hi
                 cut = if lo == 0 then w else primListPoke w (lo*n+lo-1) 0
             in if hi == lo then go cut (hi-1) left 0
                else if hi == lo+1 then go (finishPair cut n lo) (lo-1) left 0
                else if left == 0 then Nothing
                else go (sweep cut n lo hi age) hi (left-1) (age+1)
  in if not (finite eps) || eps <= 0 || eps >= 1 || limit < 0 then Nothing
     else case reduce a vectors of
       Just w -> go w (n-1) limit 0
       Nothing -> Nothing

unpack :: Int -> Maybe [Double] -> Maybe (M.Matrix,M.Matrix)
unpack _ Nothing = Nothing
unpack n (Just w) =
  if all finite w then Just (M.generate n n (\i j -> entry w n (n+j) i),M.generate n n (entry w n))
  else Nothing

-- A = Q H Q^T, with H upper Hessenberg.
hessenberg :: M.Matrix -> Maybe (M.Matrix,M.Matrix)
hessenberg a = unpack (M.rows a) (reduce a True)

-- A = Q T Q^T, with isolated 2x2 blocks for conjugate pairs.
-- The budget counts whole sweeps. A split consumes no budget.
realSchur :: M.Matrix -> Double -> Int -> Maybe (M.Matrix,M.Matrix)
realSchur a eps limit = case M.schurBlocks a eps limit of
  Just result -> Just result
  Nothing -> unpack (M.rows a) (iterateQR a True eps limit)

eigenvalues :: M.Matrix -> Double -> Int -> Maybe [Complex Double]
eigenvalues a eps limit =
  let n = M.rows a
      walk w i acc =
        if i < 0 then Just acc
        else let re = entry w n i i
             in if i == 0 || entry w n i (i-1) == 0 then walk w (i-1) ((re :+ 0):acc)
                else let im = sqrt (abs (entry w n i (i-1)))*sqrt (abs (entry w n (i-1) i))
                     in if finite im then walk w (i-2) ((re :+ im):(re :+ (negate im)):acc) else Nothing
  in case iterateQR a False eps limit of
       Nothing -> Nothing
       Just w -> if all finite w then walk w (n-1) [] else Nothing
