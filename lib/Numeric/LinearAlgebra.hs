module Numeric.LinearAlgebra
  ( fromRows, toRows, identity, transpose, add, scale, dot, matVec, trace
  , solve, solveMany, determinant, inverse, cholesky ) where

import FastPrelude
import Data.Matrix (Matrix, rows, columns, at, generate)
import qualified Data.Vector as V
import Numeric.Stable

fromRows :: [[Double]] -> Maybe Matrix
fromRows [] = Just (generate 0 0 (\_ _ -> 0))
fromRows xss@(xs:_) =
  let n = length xs
  in if all (\r -> length r == n) xss
     then let flat = V.fromList (concat xss)
          in Just (generate (length xss) n (\i j -> flat V.! (i*n+j)))
     else Nothing

toRows :: Matrix -> [[Double]]
toRows a = map (\i -> map (at a i) [0..columns a-1]) [0..rows a-1]

identity :: Int -> Matrix
identity n = generate n n (\i j -> if i == j then 1 else 0)

transpose :: Matrix -> Matrix
transpose a = generate (columns a) (rows a) (\i j -> at a j i)

add :: Matrix -> Matrix -> Maybe Matrix
add a b =
  if rows a /= rows b || columns a /= columns b then Nothing
  else Just (generate (rows a) (columns a) (\i j -> at a i j + at b i j))

scale :: Double -> Matrix -> Matrix
scale x a = generate (rows a) (columns a) (\i j -> x * at a i j)

dot :: [Double] -> [Double] -> Maybe Double
dot a b = if length a /= length b then Nothing else checked (compensatedSum (zipWith (*) a b))

matVec :: Matrix -> [Double] -> Maybe [Double]
matVec a xs =
  if columns a /= length xs then Nothing
  else let v = V.fromList xs
           row i =
             let go j z = if j == columns a then z else go (j+1) (z + at a i j * (v V.! j))
             in go 0 0.0
           result = map row [0..rows a-1]
       in if all finite result then Just result else Nothing

trace :: Matrix -> Maybe Double
trace a = if rows a /= columns a then Nothing
          else checked (compensatedSum (map (\i -> at a i i) [0..rows a-1]))

-- One private row-major augmentation [A | B]. At step k, columns
-- 0..k-1 are identity columns. Pivot on the largest absolute entry.
-- A missing solution denotes a singular matrix, distinct from bad input.
reduce :: Matrix -> Matrix -> Maybe (Double,Maybe Matrix)
reduce a b =
  let n = rows a
      q = columns b
      w = n+q
      get buf i j = primPackedAt buf (i*w+j)
      put buf i j v = primListPoke buf (i*w+j) v
      fill i j buf =
        if i == n then Just buf
        else if j == w then fill (i+1) 0 buf
        else let x = if j < n then at a i j else at b i (j-n)
             in if finite x then fill i (j+1) (put buf i j x) else Nothing
      step k det buf =
        if k == n then
          let result = generate n q (\i j -> get buf i (n+j))
          in Just (det,Just result)
        else let best i p =
                   if i == n then p
                   else if abs (get buf i k) > abs (get buf p k) then best (i+1) i
                        else best (i+1) p
                 p = best (k+1) k
                 pivot = get buf p k
                 normalize j acc =
                   if j == w then Just acc
                   else let x = get acc p j / pivot
                            y = get acc k j
                            swapped = if p == k then acc else put acc p j y
                        in if finite x then normalize (j+1) (put swapped k j x) else Nothing
                 clear i acc =
                   if i == n then Just acc
                   else if i == k then clear (i+1) acc
                   else let f = get acc i k
                            sub j d =
                              if j == w then Just d
                              else let x = get d i j - f * get d k j
                                   in if finite x then sub (j+1) (put d i j x) else Nothing
                        in case sub (k+1) (put acc i k 0.0) of
                          Nothing -> Nothing
                          Just next -> clear (i+1) next
             in if pivot == 0 then Just (0,Nothing)
                else case normalize k buf of
                  Nothing -> Nothing
                  Just norm -> case clear 0 norm of
                    Nothing -> Nothing
                    Just next -> step (k+1) (det * (if p == k then pivot else negate pivot)) next
  in if columns a /= n || rows b /= n || n == 0 || q > quot (quot maxBound 8) n - n
     then Nothing
     else case fill 0 0 (primListAlloc (n*w)) of
       Nothing -> Nothing
       Just buf -> step 0 1.0 buf

solveMany :: Matrix -> Matrix -> Maybe Matrix
solveMany a b = case reduce a b of
  Nothing -> Nothing
  Just (_,x) -> x

solve :: Matrix -> [Double] -> Maybe [Double]
solve a xs =
  if rows a /= length xs then Nothing
  else let v = V.fromList xs
           rhs = generate (rows a) 1 (\i _ -> v V.! i)
       in case solveMany a rhs of
         Nothing -> Nothing
         Just x -> Just (map (\i -> at x i 0) [0..rows a-1])

determinant :: Matrix -> Maybe Double
determinant a =
  case reduce a (generate (rows a) 0 (\_ _ -> 0)) of
    Nothing -> Nothing
    Just (x,_) -> checked x

inverse :: Matrix -> Maybe Matrix
inverse a = if rows a /= columns a then Nothing else solveMany a (identity (rows a))

-- Require exact symmetry and positive pivots. No automatic regularization.
cholesky :: Matrix -> Maybe Matrix
cholesky a =
  let n = rows a
      go i j buf =
        if i == n then Just (generate n n (\r c -> if c > r then 0.0 else primPackedAt buf (r*n+c)))
        else if j > i then go (i+1) 0 buf
        else if at a i j /= at a j i then Nothing
        else let accum k z =
                   if k == j then z
                   else accum (k+1) (z-primPackedAt buf (i*n+k)*primPackedAt buf (j*n+k))
                 d = accum 0 (at a i j)
             in if not (finite d) || (i == j && d <= 0) then Nothing
                else let x = if i == j then sqrt d else d / primPackedAt buf (j*n+j)
                     in if finite x then go i (j+1) (primListPoke buf (i*n+j) x) else Nothing
  in if n == 0 || n /= columns a then Nothing else go 0 0 (primListAlloc (n*n))
