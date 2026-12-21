-- Zero-based compressed sparse rows. Column indices within a row are
-- strictly increasing. Only constructors below can create the three arrays.
module Numeric.Sparse
  ( CSR, rows, columns, stored, fromCSR, fromTriples, toTriples
  , transpose, multiplyVector, multiplyDense, conjugateGradient, jacobiCG, bicgstab
  , LDL, factorLDL, factorNNZ, solveLDL ) where

import FastPrelude
import Data.List (sortBy)
import qualified Data.Vector as V
import qualified Data.Matrix as M
import Numeric.Stable

sparseKernel :: Int -> Int -> Int -> Int -> [Int] -> [Int] -> [Double] -> [Double] -> [Double]
sparseKernel = _primitive "fast.sparseF64"

data CSR = CSR Int Int Int (V.Vector Int) (V.Vector Int) (V.Vector Double)

rows :: CSR -> Int
rows (CSR m _ _ _ _ _) = m

columns :: CSR -> Int
columns (CSR _ n _ _ _ _) = n

stored :: CSR -> Int
stored (CSR _ _ _ _ _ xs) = V.length xs

fromCSR :: Int -> Int -> [Int] -> [Int] -> [Double] -> Maybe CSR
fromCSR m n starts cols vals =
  let z = length vals
      p = V.fromList starts
      q = V.fromList cols
      -- With strictly increasing columns, the endpoints certify
      -- contiguity. Remember it once, including for variable row sizes.
      -- Negative means general CSR. Zero means contiguous rows.
      -- A positive width also certifies a sliding diagonal band.
      layout i width =
        if i == m then width
        else let l = p V.! i
                 r = p V.! (i+1)
             in if l == r then layout (i+1) 0
                else if q V.! (r-1) - q V.! l /= r-l-1 then -1
                else if width == r-l && q V.! l - q V.! 0 == i then layout (i+1) width
                else layout (i+1) 0
      check i =
        if i == m then p V.! m == z
        else let l = p V.! i
                 r = p V.! (i+1)
                 walk t prev =
                   if t == r then True
                   else let j = q V.! t in if j > prev && j < n then walk (t+1) j else False
             in if l <= r && r <= z && walk l (-1) then check (i+1) else False
  in if m < 0 || n < 0 || m == maxBound || length starts /= m+1 ||
        length cols /= z || not (all finite vals) || p V.! 0 /= 0 || not (check 0)
     then Nothing else Just (CSR m n (layout 0 (if m == 0 then 0 else p V.! 1)) p q (V.fromList vals))

-- Accept arbitrary order, sum duplicates, discard exact zero totals.
fromTriples :: Int -> Int -> [(Int,Int,Double)] -> Maybe CSR
fromTriples m n triples =
  let valid (i,j,x) = i >= 0 && i < m && j >= 0 && j < n && finite x
      order (i,j,_) (k,l,_) = if i == k then compare j l else compare i k
      merge i j s ((k,l,y):xs) | i == k && j == l = merge i j (s+y) xs
      merge i j s rest = (s,rest)
      build i xs count ps js vs =
        if i == m then fromCSR m n (reverse ps) (reverse js) (reverse vs)
        else case xs of
          ((r,j,x):ys) | r == i ->
            let (v,zs) = merge i j x ys
            in if not (finite v) then Nothing
               else if v == 0 then build i zs count ps js vs
               else build i zs (count+1) ps (j:js) (v:vs)
          _ -> build (i+1) xs count (count:ps) js vs
  in if m < 0 || n < 0 || m >= quot maxBound 8 || not (all valid triples) then Nothing
     else build 0 (sortBy order triples) 0 [0] [] []

toTriples :: CSR -> [(Int,Int,Double)]
toTriples (CSR m _ _ p q v) =
  let go i t acc =
        if i == m then reverse acc
        else if t == p V.! (i+1) then go (i+1) t acc
        else go i (t+1) ((i,q V.! t,v V.! t):acc)
  in go 0 0 []

transpose :: CSR -> Maybe CSR
-- Count the surviving entries in each column, then scatter in source
-- row order. Each output row is already strictly increasing. As with
-- fromTriples, neither positive nor negative zero is stored.
transpose (CSR m n _ p q v) =
  if n >= quot maxBound 8 then Nothing
  else
    let z = V.length v
        next = intWork n
        starts = intWork (n+1)
        clear j =
          if j == n then ()
          else let _ = primListPoke next j 0 in clear (j+1)
        count t =
          if t == z then ()
          else if v V.! t == 0 then count (t+1)
          else let j = q V.! t
                   _ = primListPoke next j (primPackedAt next j+1)
               in count (t+1)
        prefix j base =
          let _ = primListPoke starts j base
          in if j == n then base
             else let end = base + primPackedAt next j
                      _ = primListPoke next j base
                  in prefix (j+1) end
        _ = clear 0
        _ = count 0
        total = prefix 0 0
        indices = intWork total
        values = realWork total
        fill i t =
          if i == m then fromCSR n m starts indices values
          else if t == p V.! (i+1) then fill (i+1) t
          else if v V.! t == 0 then fill i (t+1)
          else let j = q V.! t
                   k = primPackedAt next j
                   _ = primListPoke indices k i
                   _ = primListPoke values k (v V.! t)
                   _ = primListPoke next j (k+1)
               in fill i (t+1)
    in fill 0 0

rowDot :: Bool -> V.Vector Int -> V.Vector Int -> V.Vector Double -> Int -> (Int -> Double) -> Double
rowDot runs p q v i x =
  let start = p V.! i
      end = p V.! (i+1)
      linear t j s =
        if t == end then s else linear (t+1) (j+1) (s+v V.! t*x j)
      go t s = if t == end then s else go (t+1) (s+v V.! t*x (q V.! t))
  in if start == end then 0
     else if runs then linear start (q V.! start) 0
     else go start 0

multiplyVector :: CSR -> V.Vector Double -> Maybe (V.Vector Double)
multiplyVector a x =
  if columns a /= V.length x then Nothing else multiplyMatched a x

-- Private continuation of the shape check. The indexed caller can
-- establish this same precondition before reaching the raw wrapper.
multiplyMatched :: CSR -> V.Vector Double -> Maybe (V.Vector Double)
multiplyMatched a@(CSR _ _ runs offsets indices vals) x =
  if runs > 0 then
    let first = indices V.! 0
        count = rows a
        pair i buf =
          if i == count then buf
          else if i+1 == count then primListPoke buf i (rowDot True offsets indices vals i (\j -> x V.! j))
          else let start = i*runs
                   go j s t =
                     if j == runs then (s,t)
                     -- Adjacent rows share three of every four inputs.
                     -- Preserve the original addition order in each row.
                     else if runs-j >= 4 then
                       let x0 = x V.! (first+i+j)
                           x1 = x V.! (first+i+j+1)
                           x2 = x V.! (first+i+j+2)
                           x3 = x V.! (first+i+j+3)
                           x4 = x V.! (first+i+j+4)
                           a = start+j
                           b = a+runs
                           l = s+vals V.! a*x0+vals V.! (a+1)*x1
                           r = t+vals V.! b*x1+vals V.! (b+1)*x2
                       in go (j+4) (l+vals V.! (a+2)*x2+vals V.! (a+3)*x3)
                                   (r+vals V.! (b+2)*x3+vals V.! (b+3)*x4)
                     else let u = x V.! (first+i+j)
                              w = x V.! (first+i+j+1)
                          in go (j+1) (s+vals V.! (start+j)*u) (t+vals V.! (start+runs+j)*w)
                   (l,r) = go 0 0 0
               in pair (i+2) (primListPoke (primListPoke buf i l) (i+1) r)
    in Just (V.fromList (pair 0 (primListAlloc count)))
  else Just (V.generate (rows a) (\i -> rowDot (runs >= 0) offsets indices vals i (\j -> x V.! j)))

multiplyDense :: CSR -> M.Matrix -> Maybe M.Matrix
multiplyDense a@(CSR _ _ runs offsets indices vals) b =
  if columns a /= M.rows b || (rows a > 0 && M.columns b > quot (quot maxBound 8) (rows a))
  then Nothing
  else Just (M.generate (rows a) (M.columns b) (\i j -> rowDot (runs >= 0) offsets indices vals i (\k -> M.at b k j)))

-- Monomorphic allocations keep each workspace shared by all inner loops.
intWork :: Int -> [Int]
intWork n = primListAlloc n

realWork :: Int -> [Double]
realWork n = primListAlloc n

-- Natural-order sparse SPD factorization. L has implicit unit diagonal
-- and strictly lower columns stored by increasing row. The returned
-- arrays are read-only and can serve any number of right hand sides.
data LDL = LDL Int [Int] [Int] [Double] [Double] | TriLDL Int [Double] [Double] | ProfileLDL Int [Double]

factorNNZ :: LDL -> Int
factorNNZ (LDL n ptr _ _ _) = n + primPackedAt ptr n
factorNNZ (TriLDL n _ _) = 2*n-1
factorNNZ (ProfileLDL n f) = length f-n-1

-- Contiguity is certified when CSR is built. Checking each row's start
-- and first column now suffices to certify the full three-diagonal pattern.
tridiagonal :: CSR -> Bool
tridiagonal (CSR n m runs p q v) =
  let go i = if i == n then True
             else let start = if i == 0 then 0 else 3*i-1
                  in if p V.! i == start && q V.! start == max 0 (i-1) then go (i+1) else False
  in n == m && n >= 2 && n < quot maxBound 3 && runs >= 0 && V.length v == 3*n-2 && go 0

-- No symbolic phase, fill, or row indices are needed in this case.
factorTri :: Int -> V.Vector Double -> Maybe LDL
factorTri n v =
  let sub = realWork (n-1)
      diag = realWork n
      go i d =
        if d <= 0 || not (finite d) then Nothing
        else let _ = primListPoke diag i d
             in if i == n-1 then Just (TriLDL n sub diag)
                else let c = v V.! (3*i+1)
                         l = c/d
                         _ = primListPoke sub i l
                     in if c /= v V.! (3*i+2) then Nothing
                        else go (i+1) (v V.! (3*i+3)-l*c)
  in go 0 (v V.! 0)

lookupEntry :: V.Vector Int -> V.Vector Int -> V.Vector Double -> Int -> Int -> Double
lookupEntry p q v i j =
  let find l r =
        if l == r then 0
        else let m = l+quot (r-l) 2
                 k = q V.! m
             in if k < j then find (m+1) r else if k > j then find l m else v V.! m
  in find (p V.! i) (p V.! (i+1))

-- Check both triangles, including entries present on just one side.
symmetric :: CSR -> Bool
symmetric (CSR n m _ p q v) =
  let go i t =
        if i == n then True
        else if t == p V.! (i+1) then go (i+1) t
        else let j = q V.! t
             in if j == i || v V.! t == lookupEntry p q v j i then go i (t+1) else False
  in n == m && go 0 0

-- The limit is the maximum number of strictly lower slots, including
-- structural fill. Check the complete symbolic count before allocating L.
factorLDL :: CSR -> Int -> Maybe LDL
factorLDL a@(CSR n m _ p q v) budget =
  if m /= n || n <= 0 || n >= quot maxBound 32 || budget < 0 then Nothing
  else if tridiagonal a then (if n-1 > budget then Nothing else factorTri n v)
  else let f = sparseKernel 2 n 0 budget (V.toList p) (V.toList q) (V.toList v) []
       in if null f then factorTree a budget else Just (ProfileLDL n f)

-- Irregular patterns use exact elimination-tree reach sets.
factorTree :: CSR -> Int -> Maybe LDL
factorTree a@(CSR n _ _ p q v) budget =
  if not (symmetric a) then Nothing
  else
  let parent = intWork n
      flag = intWork n
      next = intWork n
      ptr = intWork (n+1)
      initialize i =
        if i == n then ()
        else let _ = primListPoke parent i (-1)
                 _ = primListPoke flag i (-1)
                 _ = primListPoke next i 0
             in initialize (i+1)
      -- A CSR lower row gives one upper column of the transpose.
      -- Mark the elimination-tree path once for each new target row.
      reach k i =
        if primPackedAt flag i == k then ()
        else let up = primPackedAt parent i
                 j = if up < 0 then k else up
                 _ = primListPoke parent i j
                 _ = primListPoke flag i k
                 _ = primListPoke next i (primPackedAt next i+1)
             in reach k j
      symbolic k t =
        if t == p V.! (k+1) || q V.! t >= k then ()
        else let _ = reach k (q V.! t) in symbolic k (t+1)
      count k =
        if k == n then ()
        else let _ = primListPoke flag k k
                 _ = symbolic k (p V.! k)
             in count (k+1)
      prefix k total =
        let _ = primListPoke ptr k total
        in if k == n then total
           else let used = primPackedAt next k
                    _ = primListPoke next k total
                    _ = primListPoke flag k (-1)
                in if used > budget-total || used > quot maxBound 8-total then -1
                   else prefix (k+1) (total+used)
      _ = initialize 0
      _ = count 0
      nz = prefix 0 0
  in if nz < 0 then Nothing
     else
     let idx = intWork nz
         val = realWork nz
         diag = realWork n
         y = V.toList (V.replicate n 0)
         stack = intWork n
         -- A path is pushed in reverse order into the unused suffix.
         -- Every mark is unique for row k, so the two ends never cross.
         push k i len =
           if primPackedAt flag i == k then len
           else let _ = primListPoke flag i k
                    _ = primListPoke stack len i
                in push k (primPackedAt parent i) (len+1)
         move top len =
           if len == 0 then top
           else let _ = primListPoke stack (top-1) (primPackedAt stack (len-1))
                in move (top-1) (len-1)
         scatter k t top =
           if t == p V.! (k+1) || q V.! t > k then top
           else let i = q V.! t
                    _ = primListPoke y i (v V.! t)
                    len = push k i 0
                in scatter k (t+1) (move top len)
         update t end s =
           if t == end then ()
           else let j = primPackedAt idx t
                    _ = primListPoke y j (primPackedAt y j-primPackedAt val t*s)
                in update (t+1) end s
         eliminate k pos d =
           if pos == n then d
           else let i = primPackedAt stack pos
                    s = primPackedAt y i
                    _ = primListPoke y i 0
                    end = primPackedAt next i
                    _ = update (primPackedAt ptr i) end s
                    l = s/primPackedAt diag i
                    _ = primListPoke idx end k
                    _ = primListPoke val end l
                    _ = primListPoke next i (end+1)
                in eliminate k (pos+1) (d-l*s)
         factor k =
           if k == n then Just (LDL n ptr idx val diag)
           else let _ = primListPoke flag k k
                    top = scatter k (p V.! k) n
                    d = eliminate k top (primPackedAt y k)
                in if d <= 0 || not (finite d) then Nothing
                   else let _ = primListPoke y k 0
                            _ = primListPoke diag k d
                        in factor (k+1)
     in factor 0

-- Forward scatter, diagonal scaling, reverse gather. Never mutate b.
solveLDL :: LDL -> [Double] -> Maybe [Double]
solveLDL (ProfileLDL n f) b =
  if length b /= n then Nothing
  else let vec = V.fromList b
           rhs = if primListSpan (V.toList vec) > 0 then V.toList vec
                 else V.toList (V.generate n (\i -> vec V.! i))
           x = sparseKernel 3 n 0 0 [] [] f rhs
       in if null x then Nothing else Just x
solveLDL (TriLDL n sub diag) b =
  if length b /= n then Nothing
  else
  let rhs = V.fromList b
      x = realWork n
      walk i s =
        let _ = primListPoke x i (s/primPackedAt diag i)
        in if i == n-1 then ()
           else walk (i+1) (rhs V.! (i+1)-primPackedAt sub i*s)
      back i s =
        if not (finite s) then Nothing
        else let _ = primListPoke x i s
             in if i == 0 then Just x
                else back (i-1) (primPackedAt x (i-1)-primPackedAt sub (i-1)*s)
      _ = walk 0 (rhs V.! 0)
  in back (n-1) (primPackedAt x (n-1))
solveLDL (LDL n ptr idx val diag) b =
  if length b /= n || not (all finite b) then Nothing
  else
  let rhs = V.fromList b
      x = V.toList (V.generate n (\i -> rhs V.! i))
      scatter t end s =
        if t == end then ()
        else let j = primPackedAt idx t
                 _ = primListPoke x j (primPackedAt x j-primPackedAt val t*s)
             in scatter (t+1) end s
      forward i =
        if i == n then ()
        else let s = primPackedAt x i
                 _ = scatter (primPackedAt ptr i) (primPackedAt ptr (i+1)) s
                 _ = primListPoke x i (s/primPackedAt diag i)
             in forward (i+1)
      gather t end s =
        if t == end then s
        else gather (t+1) end (s-primPackedAt val t*primPackedAt x (primPackedAt idx t))
      backward i =
        if i < 0 then Just x
        else let s = gather (primPackedAt ptr i) (primPackedAt ptr (i+1)) (primPackedAt x i)
             in if not (finite s) then Nothing
                else let _ = primListPoke x i s in backward (i-1)
      _ = forward 0
  in backward (n-1)

-- All iterative methods use an absolute 2-norm tolerance. A small
-- recursive residual is only a request to check the true residual.
-- The solver owns all writable arrays; neither b nor CSR is overwritten.
conjugateGradient :: CSR -> [Double] -> Double -> Int -> Maybe [Double]
conjugateGradient = krylov 0

-- Jacobi-preconditioned CG. Requires SPD, as does conjugateGradient.
jacobiCG :: CSR -> [Double] -> Double -> Int -> Maybe [Double]
jacobiCG = krylov 1

-- Unsymmetric systems. Breakdown, overflow or exhaustion returns Nothing.
bicgstab :: CSR -> [Double] -> Double -> Int -> Maybe [Double]
bicgstab = krylov 2

krylov :: Int -> CSR -> [Double] -> Double -> Int -> Maybe [Double]
krylov mode a@(CSR n m runs ptr idx val) b tol limit =
  if m /= n || length b /= n || limit < 0 || tol <= 0 || not (finite tol)
  then Nothing
  else if n == 0 then Just []
  else let rhs = V.toList (V.fromList b)
           native = if mode == 1 then []
                    else sparseKernel (if mode == 0 then 0 else 1) n (f64ToBits tol) limit
                                      (V.toList ptr) (V.toList idx) (V.toList val) rhs
       in if not (null native) then Just native
          else if not (all finite rhs) then Nothing
          else portableKrylov mode a rhs tol limit

portableKrylov :: Int -> CSR -> [Double] -> Double -> Int -> Maybe [Double]
portableKrylov mode a@(CSR n _ runs ptr idx val) b tol limit =
  let rhs = V.fromList b
      peak i s = if i == n then s else peak (i+1) (max s (abs (rhs V.! i)))
      mag = peak 0 0
      -- Protect the initial squared norm from overflow and underflow.
      scale = if mag > 1.0e100 || (mag > 0 && mag < 1.0e-100) then mag else 1
      goal = tol/scale
      x = V.toList (V.replicate n 0)
      r = V.toList (V.generate n (\i -> rhs V.! i/scale))
      p = realWork n
      v = realWork n
      band = tridiagonal a
      mv z i =
        if band && i > 0 && i+1 < n then
          let t = 3*i
          in val V.! (t-1)*primPackedAt z (i-1)+val V.! t*primPackedAt z i+val V.! (t+1)*primPackedAt z (i+1)
        else rowDot (runs >= 0) ptr idx val i (primPackedAt z)
      put z i a = let _ = primListPoke z i a in ()
      matDot z dst w i total =
        if i == n then total
        else let y = mv z i
                 _ = put dst i y
             in matDot z dst w (i+1) (total+y*primPackedAt w i)
      accept i size =
        if i == n then if size <= tol then Just x else Nothing
        else let e = rhs V.! i-mv x i
             in if not (finite e) then Nothing else accept (i+1) (hypot size e)
      finish i =
        if i == n || scale == 1 then accept 0 0
        else let _ = put x i (primPackedAt x i*scale) in finish (i+1)
      norm i total =
        if i == n then total
        else let s = primPackedAt r i in norm (i+1) (total+s*s)
      rr = norm 0 0
  in if sqrt rr <= goal then accept 0 0
     else if limit == 0 || not (finite rr) then Nothing
     else if mode /= 2 then
       let diag = if mode == 0 then [] else V.toList (V.generate n (\i -> lookupEntry ptr idx val i i))
           pre i s = if mode == 0 then s else s/primPackedAt diag i
           start i total =
             if i == n then total
             else if mode == 1 && primPackedAt diag i <= 0 then -1
             else let s = primPackedAt r i
                      z = pre i s
                      _ = put p i z
                  in start (i+1) (total+s*z)
           update i alpha total =
             if i == n then total
             else let s = primPackedAt r i-alpha*primPackedAt v i
                      _ = put x i (primPackedAt x i+alpha*primPackedAt p i)
                      _ = put r i s
                  in update (i+1) alpha (total+s*s)
           weighted i total =
             if i == n then total
             else let s = primPackedAt r i in weighted (i+1) (total+s*pre i s)
           direction i beta =
             if i == n then ()
             else let _ = put p i (pre i (primPackedAt r i)+beta*primPackedAt p i)
                  in direction (i+1) beta
           cg rho left =
             if left <= 0 || rho <= 0 || not (finite rho) then Nothing
             else let den = matDot p v p 0 0
                  in if den <= 0 || not (finite den) then Nothing
                     else let ss = update 0 (rho/den) 0
                          in if not (finite ss) then Nothing
                             else if sqrt ss <= goal then finish 0
                             else let next = if mode == 0 then ss else weighted 0 0
                                      _ = direction 0 (next/rho)
                                  in cg next (left-1)
       in cg (start 0 0) limit
     else
       let shadow = V.toList (V.generate n (\i -> rhs V.! i/scale))
           t = realWork n
           dot z w i total =
             if i == n then total
             else dot z w (i+1) (total+primPackedAt z i*primPackedAt w i)
           direction i first beta omega =
             if i == n then ()
             else let term = if first then 0 else beta*(primPackedAt p i-omega*primPackedAt v i)
                      _ = put p i (primPackedAt r i+term)
                  in direction (i+1) first beta omega
           update i alpha dx dr total =
             if i == n then total
             else let s = primPackedAt r i-alpha*primPackedAt dr i
                      _ = put x i (primPackedAt x i+alpha*primPackedAt dx i)
                      _ = put r i s
                  in update (i+1) alpha dx dr (total+s*s)
           bi left prev alpha omega =
             if left == 0 then Nothing
             else let rho = dot shadow r 0 0
                      beta = (rho/prev)*(alpha/omega)
                      _ = direction 0 (left == limit) beta omega
                      den = matDot p v shadow 0 0
                  in if rho == 0 || den == 0 || not (finite rho && finite den) then Nothing
                     else let a = rho/den
                              ss = update 0 a p v 0
                          in if not (finite ss) then Nothing
                             else if sqrt ss <= goal then finish 0
                             else let ts = matDot r t r 0 0
                                      tt = dot t t 0 0
                                  in if tt == 0 || not (finite ts && finite tt) then Nothing
                                     else let w = ts/tt
                                              next = update 0 w r t 0
                                          in if w == 0 || not (finite w && finite next) then Nothing
                                             else if sqrt next <= goal then finish 0
                                             else bi (left-1) rho a w
       in bi limit 1 1 1
