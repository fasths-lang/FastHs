-- Explicit alternatives for large operands in the base-10^9 Integer format.
module Data.Integer.Fast (square, multiply, divide) where

zeros :: Int -> [Int]
zeros n =
  let go i b = if i == n then b else go (i+1) (primListPoke b i 0)
  in go 0 (primListAlloc n)

-- Each cross product occurs twice. With base B the intermediate is below
-- 2*B^2 + 2*B, so the carry may have two digits but the product fits in Int.
square :: Integer -> Integer
square (Integer _ xs) =
  let n = abs (primListSpan xs)
      inner xi i j c b =
        if j >= n && c == 0 then b
        else let k = i+j
                 v = if j >= n then 0
                     else xi * primPackedAt xs j * (if i == j then 1 else 2)
                 s = primPackedAt b k + c + v
             in inner xi i (j+1) (quot s limbBase) (primListPoke b k (rem s limbBase))
      outer i b =
        if i == n then mkInteger False b
        else let xi = primPackedAt xs i
             in if xi == 0 then outer (i+1) b else outer (i+1) (inner xi i i 0 b)
  in if n < 2 then mkInteger False (mulNat xs xs) else outer 0 (zeros (2*n))

addAt :: [Int] -> Int -> [Int] -> [Int]
addAt src start buf =
  let n = abs (primListSpan src)
      go i carry b =
        if i >= n && carry == 0 then b
        else let j = start+i
                 v = if i >= n then 0 else primPackedAt src i
                 s = primPackedAt b j + carry + v
             in if s >= limbBase then go (i+1) 1 (primListPoke b j (s-limbBase))
                else go (i+1) 0 (primListPoke b j s)
  in go 0 0 buf

karatsuba :: [Int] -> [Int] -> [Int]
karatsuba xs ys =
  let nx = abs (primListSpan xs)
      ny = abs (primListSpan ys)
      m = quot (max nx ny) 2
  in if min nx ny <= 48 || min nx ny <= m then mulNat xs ys
     else let x0 = trimPacked (primListSlice xs 0 m) m
              y0 = trimPacked (primListSlice ys 0 m) m
              x1 = primListSlice xs m (nx-m)
              y1 = primListSlice ys m (ny-m)
              z0 = karatsuba x0 y0
              z2 = karatsuba x1 y1
              cross = karatsuba (addNat x0 x1) (addNat y0 y1)
              z1 = subNat (subNat cross z0) z2
              out = addAt z2 (2*m) (addAt z1 m (addAt z0 0 (zeros (nx+ny))))
          in trimPacked out (nx+ny)

multiply :: Integer -> Integer -> Integer
multiply (Integer sx xs) (Integer sy ys) = mkInteger (sx /= sy) (karatsuba xs ys)

-- A single private, normalized dividend doubles as the remainder. The
-- quotient estimate uses the top two digits. On overestimate add the divisor
-- back until the signed top digit is nonnegative, without allocating a product.
divideNat :: [Int] -> [Int] -> ([Int], [Int])
divideNat xs ys =
  let n = abs (primListSpan xs)
      m = abs (primListSpan ys)
  in if m < 2 || n < m || cmpNat xs ys /= GT then divModNat xs ys
     else
       let scale = quot limbBase (primPackedAt ys (m-1) + 1)
           v = mulNatSingle ys scale
           top = primPackedAt v (m-1)
           normalize i carry b =
             if i == n then primListPoke b n carry
             else let p = primPackedAt xs i * scale + carry
                  in normalize (i+1) (quot p limbBase) (primListPoke b i (rem p limbBase))
           correct j q high k carry b =
             if high >= 0 then (q, primListPoke b (j+m) high)
             else if k == m then correct j (q-1) (high+carry) 0 0 b
             else let s = primPackedAt b (j+k) + primPackedAt v k + carry
                  in if s >= limbBase then correct j q high (k+1) 1 (primListPoke b (j+k) (s-limbBase))
                     else correct j q high (k+1) 0 (primListPoke b (j+k) s)
           subtractAt j q k carry b =
             if k == m then correct j q (primPackedAt b (j+m)-carry) 0 0 b
             else let p = primPackedAt v k * q + carry
                      d = primPackedAt b (j+k) - rem p limbBase
                      c = quot p limbBase
                  in if d < 0 then subtractAt j q (k+1) (c+1) (primListPoke b (j+k) (d+limbBase))
                     else subtractAt j q (k+1) c (primListPoke b (j+k) d)
           go j b out =
             if j < 0 then
               let r = trimPacked (primListSlice b 0 m) m
                   unscaled = if scale == 1 then r else fst (divModNat r (singleLimb scale))
               in (trimPacked out (n-m+1), unscaled)
             else let s = primPackedAt b (j+m) * limbBase + primPackedAt b (j+m-1)
                      est = min (limbBase-1) (quot s top)
                      (digit, rest) = subtractAt j est 0 0 b
                  in go (j-1) rest (primListPoke out j digit)
       in go (n-m) (normalize 0 0 (primListAlloc (n+1))) (primListAlloc (n-m+1))

-- Signed quotient truncated towards zero, remainder has the dividend's sign.
divide :: Integer -> Integer -> (Integer, Integer)
divide (Integer sx xs) (Integer sy ys) =
  let (q,r) = divideNat xs ys
  in (mkInteger (sx /= sy) q, mkInteger sx r)
