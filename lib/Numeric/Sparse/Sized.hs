-- The three indices denote rows, columns and stored entries. The raw
-- constructor still checks monotonic offsets, columns and finite values.
module Numeric.Sparse.Sized (CSR, fromCSR, rows, columns, stored, transpose, spmv) where

import FastPrelude
import Data.Sized (Size, Vec, sizeInt, toSize, forget, fromVector, Package(Pack))
import qualified Data.Vector as V
import qualified Numeric.Sparse as S

newtype CSR (m :: Nat) (n :: Nat) (z :: Nat) = Compressed S.CSR

fromCSR :: foreach (m :: Size) -> foreach (n :: Size) ->
           Vec (m + 1) Int -> Vec z Int -> Vec z Double -> Maybe (CSR m n z)
fromCSR m n offsets columns values =
  case S.fromCSR (sizeInt m) (sizeInt n) (V.toList (forget offsets))
                 (V.toList (forget columns)) (V.toList (forget values)) of
    Just a -> Just (Compressed a)
    Nothing -> Nothing

rows :: CSR m n z -> Size
rows (Compressed a) =
  case toSize (S.rows a) of
    Just n -> n
    Nothing -> error "invalid CSR row count"

columns :: CSR m n z -> Size
columns (Compressed a) = case toSize (S.columns a) of
  Just n -> n
  Nothing -> error "invalid CSR column count"

stored :: CSR m n z -> Size
stored (Compressed a) = case toSize (S.stored a) of
  Just n -> n
  Nothing -> error "invalid CSR entry count"

-- The raw transpose drops explicit zeros.
-- Return its actual count rather than reusing the input count.
transpose :: CSR m n z -> Maybe (some (k :: Size) | CSR n m k)
transpose (Compressed a) =
  case S.transpose a of
    Nothing -> Nothing
    Just b -> case toSize (S.stored b) of
      Just count -> Just (Pack count (Compressed b))
      Nothing -> Nothing

spmv :: CSR m n z -> Vec n Double -> Maybe (Vec m Double)
spmv matrix@(Compressed a) x =
  case S.multiplyVector a (forget x) of
    Nothing -> Nothing
    Just y -> fromVector (rows matrix) y
