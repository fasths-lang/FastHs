-- Dense binary64 matrices. Shape indices are erased. Check the output
-- allocation separately, including for products with inner dimension zero.
module Data.Matrix.Sized (Mat, generate, withShape, forget, rows, columns, at, mulVec, tryMul, tryMulNative, tryMulFast) where

import FastPrelude
import Data.Sized (Size, Fin, Vec, toSize, sizeInt, finInt, tabulate, ifoldl, Package(Pack))
import qualified Data.Matrix as M

newtype Mat (m :: Nat) (n :: Nat) = Dense M.Matrix

fits :: Int -> Int -> Bool
fits m n = m >= 0 && n >= 0 && (m == 0 || n <= quot (quot maxBound 8) m)

generate :: foreach (m :: Size) -> foreach (n :: Size) ->
            (Int -> Int -> Double) -> Maybe (Mat m n)
generate m n f =
  if fits (sizeInt m) (sizeInt n)
  then Just (Dense (M.generate (sizeInt m) (sizeInt n) f))
  else Nothing

withShape :: M.Matrix -> (some (m :: Size) | some (n :: Size) | Mat m n)
withShape a =
  case (toSize (M.rows a), toSize (M.columns a)) of
    (Just m,Just n) -> Pack m (Pack n (Dense a))
    _ -> error "invalid dense matrix"

forget :: Mat m n -> M.Matrix
forget (Dense a) = a

dimension :: Int -> Size
dimension n = case toSize n of
  Just size -> size
  Nothing -> error "invalid dense dimension"

rows :: Mat m n -> Size
rows (Dense a) = dimension (M.rows a)

columns :: Mat m n -> Size
columns (Dense a) = dimension (M.columns a)

at :: Mat m n -> Fin m -> Fin n -> Double
at (Dense a) i j = M.at a (finInt i) (finInt j)

-- Accumulate in column order, including the empty inner product.
mulVec :: Mat m n -> Vec n Double -> Vec m Double
mulVec a xs =
  tabulate (rows a) (\i -> ifoldl (\total j x -> total + at a i j * x) 0.0 xs)

tryMul :: Mat m k -> Mat k n -> Maybe (Mat m n)
tryMul (Dense a) (Dense b) =
  if fits (M.rows a) (M.columns b) then Just (Dense (M.multiply a b))
  else Nothing

-- Keep the rounding choice explicit. Both alternatives retain the
-- output byte guard, including for zero inner dimensions.
tryMulNative :: Mat m k -> Mat k n -> Maybe (Mat m n)
tryMulNative (Dense a) (Dense b) =
  if fits (M.rows a) (M.columns b) then Just (Dense (M.multiplyNative a b))
  else Nothing

tryMulFast :: Mat m k -> Mat k n -> Maybe (Mat m n)
tryMulFast (Dense a) (Dense b) =
  if fits (M.rows a) (M.columns b) then Just (Dense (M.multiplyFast a b))
  else Nothing
