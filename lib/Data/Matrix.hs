-- Dense row-major binary64 matrices. Only this module constructs views.
module Data.Matrix
  ( Matrix, generate, rows, columns, at, multiply, multiplyNative, multiplyFast, jacobiColumns, schurBlocks ) where

import FastPrelude

data Matrix = Matrix Int Int Str

readBits :: Str -> Int -> Int -> Int
readBits = _primitive "fast.binaryRead"

writeBits :: Str -> Int -> Int -> Int -> Str
writeBits = _primitive "fast.binaryWrite"

productBytes :: Int -> Int -> Int -> Int -> Str -> Str -> Str
productBytes = _primitive "fast.matmulF64"

rows :: Matrix -> Int
rows (Matrix m _ _) = m

columns :: Matrix -> Int
columns (Matrix _ n _) = n

at :: Matrix -> Int -> Int -> Double
at (Matrix m n buf) i j =
  if i < 0 || i >= m || j < 0 || j >= n then error "Data.Matrix.at: out of bounds"
  else f64FromBits (readBits buf ((i*n+j)*8) 8)

generate :: Int -> Int -> (Int -> Int -> Double) -> Matrix
generate m n f =
  if m < 0 || n < 0 || (m > 0 && n > quot (quot maxBound 8) m)
  then error "Data.Matrix.generate: invalid shape"
  else if m == 0 || n == 0 then Matrix m n ""
  else let row i j buf =
             if j == n then buf
             else row i (j+1) (writeBits buf ((i*n+j)*8) 8 (f64ToBits (f i j)))
           go i buf = if i == m then buf else go (i+1) (row i 0 buf)
       in Matrix m n (go 0 (primStrAlloc (m*n*8)))

multiplyWith :: Int -> Matrix -> Matrix -> Matrix
multiplyWith mode (Matrix m k a) (Matrix k2 n b) =
  if k /= k2 then error "Data.Matrix.multiply: incompatible dimensions"
  else Matrix m n (productBytes mode m k n a b)

-- Both functions accumulate terms in increasing inner-index order.
-- multiply rounds the product and the sum separately on every host.
multiply :: Matrix -> Matrix -> Matrix
multiply = multiplyWith 0

-- Explicitly allow one rounding per multiply-add when hardware supports
-- FMA. Results can differ from multiply, including for overflow/cancellation.
multiplyNative :: Matrix -> Matrix -> Matrix
multiplyNative = multiplyWith 1

-- Opt into block reassociation as well as FMA. Large square matrices
-- may use one or two Strassen levels with extra region workspace.
-- Prefer multiply for extreme dynamic range or reproducible rounding.
multiplyFast :: Matrix -> Matrix -> Matrix
multiplyFast = multiplyWith 2

schurBytes :: Int -> Int -> Int -> Int -> Str -> Str
schurBytes = _primitive "fast.schurF64"

jacobiBytes :: Int -> Int -> Int -> Int -> Str -> Str
jacobiBytes = _primitive "fast.jacobiF64"

-- Optional accelerated sweep for tall matrices. The two row-major
-- views are (A*V)^T and V^T. No buffer escapes on unsupported inputs.
jacobiColumns :: Matrix -> Double -> Int -> Maybe (Matrix,Matrix)
jacobiColumns (Matrix m n a) tol sweeps =
  let bytes = jacobiBytes m n (f64ToBits tol) sweeps a
      split = strLen a
  in if strLen bytes == 0 then Nothing
     else Just (Matrix n m (strSlice bytes 0 split),Matrix n n (strSlice bytes split (strLen bytes-split)))

-- Return (Q,T) using two disjoint views of one region allocation.
-- A rejected shape, failed sweep or unavailable kernel returns Nothing.
schurBlocks :: Matrix -> Double -> Int -> Maybe (Matrix,Matrix)
schurBlocks (Matrix m n input) tol steps =
  let bytes = schurBytes m n (f64ToBits tol) steps input
      split = strLen input
  in if strLen bytes == 0 then Nothing
     else Just (Matrix n n (strSlice bytes split split),Matrix n n (strSlice bytes 0 split))
