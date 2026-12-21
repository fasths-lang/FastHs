-- Finite observations only. Missing values are never removed implicitly.
module Statistics.Sample
  ( mean, trimmedMean, meanVar, variance, sd, covariance, cor, lm, quantiles, median
  , summary, iqr, mad, ranks, spearman, ecdf, hist, histogram, kernelDensity
  , Box(..), boxplot ) where

import FastPrelude
import Data.List (sort,sortOn)
import qualified Data.Vector as V
import Numeric.Stable (finite,checked,compensatedSum)
import Numeric.Distribution (normalPDF)

-- Keep the four sums independent. Combine blocks with a correction so
-- rounding in a long running total does not swamp a small new block.
reduce :: Int -> (Int -> Double) -> Double
reduce n at =
  let rest i stop s = if i >= stop then s else rest (i+1) stop (s+at i)
      block i stop a b c d =
        if stop-i < 4 then rest i stop ((a+b)+(c+d))
        else block (i+4) stop (a+at i) (b+at (i+1)) (c+at (i+2)) (d+at (i+3))
      go i s e =
        if i == n then s+e
        else let stop = min n (i+128)
                 v = block i stop 0 0 0 0
                 t = s+v
                 err = if abs s >= abs v then (s-t)+v else (v-t)+s
             in go stop t (e+err)
  in go 0 0 0

average :: V.Vector Double -> Maybe Double
average v =
  let n = V.length v
      s = compensatedSum (V.toList v)
      m = fromIntegral n
  in if n == 0 then Nothing
     else if finite s then checked (s/m)
     else checked (compensatedSum (map (/m) (V.toList v)))

mean :: [Double] -> Maybe Double
mean xs = average (V.fromList xs)

-- Remove exactly k observations at each end. Check before doubling k.
trimmedMean :: Int -> [Double] -> Maybe Double
trimmedMean k xs =
  let n = length xs
  in if k < 0 || k >= n || k >= n-k || not (all finite xs) then Nothing
     else if k == 0 then mean xs
     else mean (take (n-k-k) (drop k (sort xs)))

-- Recenter before squaring. Correct for rounding of the mean itself.
squares :: V.Vector Double -> Double -> Maybe Double
squares v m =
  let n = V.length v
      d i = v V.! i-m
      ss = reduce n (\i -> d i*d i)
      delta = reduce n d
      q = ss-delta*(delta/fromIntegral n)
  in if n < 2 || q < 0 then Nothing else checked q

-- Form raw moments together, in short blocks. Retry with centering and
-- compensated sums when subtraction, scaling or cancellation is unsafe.
correction :: Double -> Double -> Double -> Double
correction a b c = if abs a >= abs b then (a-c)+b else (b-c)+a

stable :: Double -> Double -> Double -> Bool
stable raw centeredSum removed =
  finite raw && centeredSum > 0.25*raw && removed > 1.0e-10*raw

meanVar :: [Double] -> Maybe (Double,Double)
meanVar xs =
  let v = V.fromList xs
      n = V.length v
      slow () = do
        m <- average v
        q <- squares v m
        return (m,q/fromIntegral (n-1))
      rest i end a b =
        if i == end then (a,b)
        else let x = v V.! i in rest (i+1) end (a+x) (b+x*x)
      block i end a b c d =
        if end-i < 4 then rest i end (a+b) (c+d)
        else let x = v V.! i
                 y = v V.! (i+1)
                 u = v V.! (i+2)
                 w = v V.! (i+3)
             in block (i+4) end (a+(x+y)) (b+(u+w)) (c+(x*x+y*y)) (d+(u*u+w*w))
      go i s ss e ee =
        if i == n then
          let m = (s+e)/fromIntegral n
              removed = (s+e)*m
              raw = ss+ee
              q = raw-removed
          in if stable raw q removed then Just (m,q/fromIntegral (n-1)) else slow ()
        else let end = min n (i+128)
                 (a,b) = block i end 0 0 0 0
                 t = s+a
                 u = ss+b
             in go end t u (e+correction s a t) (ee+correction ss b u)
  in if n < 128 then slow () else go 0 0 0 0 0

variance :: [Double] -> Maybe Double
variance xs = fmap snd (meanVar xs)

sd :: [Double] -> Maybe Double
sd xs = fmap sqrt (variance xs)

centered :: [Double] -> [Double] -> Maybe (Double,Double,Double,Double,Double)
centered xs ys =
  let x = V.fromList xs
      y = V.fromList ys
      n = V.length x
      slow () = do
        a <- average x
        b <- average y
        xx <- squares x a
        yy <- squares y b
        let dx i = x V.! i-a
            dy i = y V.! i-b
        xy <- checked (reduce n (\i -> dx i*dy i)-reduce n dx*(reduce n dy/fromIntegral n))
        return (a,b,xx,yy,xy)
      block i end a b c d e =
        if i == end then (a,b,c,d,e)
        else let u = x V.! i
                 v = y V.! i
             in block (i+1) end (a+u) (b+v) (c+u*u) (d+v*v) (e+u*v)
      go i a b c d e ca cb cc cd ce =
        if i == n then
          let sx = a+ca
              sy = b+cb
              u = sx/fromIntegral n
              v = sy/fromIntegral n
              xx = c+cc-sx*u
              yy = d+cd-sy*v
              xy = e+ce-sx*v
          in if stable (c+cc) xx (sx*u) && stable (d+cd) yy (sy*v) &&
                finite xy && xy*xy > 1.0e-8*xx*yy
             then Just (u,v,xx,yy,xy) else slow ()
        else let end = min n (i+128)
                 (u,v,w,t,r) = block i end 0 0 0 0 0
             in go end (a+u) (b+v) (c+w) (d+t) (e+r)
                   (ca+correction a u (a+u)) (cb+correction b v (b+v))
                   (cc+correction c w (c+w)) (cd+correction d t (d+t)) (ce+correction e r (e+r))
  in if n < 2 || n /= V.length y then Nothing
     else if n < 128 then slow () else go 0 0 0 0 0 0 0 0 0 0 0

covariance :: [Double] -> [Double] -> Maybe Double
covariance xs ys = do
  (_,_,_,_,xy) <- centered xs ys
  checked (xy/fromIntegral (length xs-1))

cor :: [Double] -> [Double] -> Maybe Double
cor xs ys = do
  (_,_,xx,yy,xy) <- centered xs ys
  if xx <= 0 || yy <= 0 then Nothing
  else fmap (min 1 . max (-1)) (checked (xy/sqrt xx/sqrt yy))

-- Simple regression with intercept; arguments are predictor, response.
lm :: [Double] -> [Double] -> Maybe (Double,Double)
lm xs ys = do
  (a,b,xx,_,xy) <- centered xs ys
  slope <- checked (xy/xx)
  intercept <- checked (b-a*slope)
  return (intercept,slope)

ordered :: [Double] -> Maybe (V.Vector Double)
ordered xs =
  if null xs || not (all finite xs) then Nothing else Just (V.fromList (sort xs))

-- One-based order statistics with endpoint padding.
blend :: V.Vector Double -> Int -> Double -> Double
blend v i h =
  let at j = v V.! (min (V.length v-1) (max 0 (j-1)))
      a = at i
      b = at (i+1)
  in if h <= 0 || a == b then a else if h >= 1 then b else (1-h)*a+h*b

-- Hyndman-Fan 1..9. Protect floor at knots except for the default type 7.
point :: V.Vector Double -> Int -> Double -> Double
point v typ p =
  let n = fromIntegral (V.length v) :: Double
      ab a = a+p*(n+1-2*a)
      z = case typ of
        3 -> p*n-0.5
        5 -> ab 0.5
        6 -> ab 0
        7 -> ab 1
        8 -> ab (1/3)
        9 -> ab (3/8)
        _ -> p*n
      fuzz = if typ == 7 then 0 else 8.881784197001252e-16
      i = floor (z*(1+fuzz)) :: Int
      h = z-fromIntegral i
      t = case typ of
        1 -> if h > 0 then 1 else 0
        2 -> if h > 0 then 1 else 0.5
        3 -> if h <= 0 && even i then 0 else 1
        _ -> if h < fuzz then 0 else h
  in blend v i t

quantiles :: Int -> [Double] -> [Double] -> Maybe [Double]
quantiles typ ps xs =
  if typ < 1 || typ > 9 || not (all (\p -> finite p && p >= 0 && p <= 1) ps) then Nothing
  else do
    v <- ordered xs
    return (map (point v typ) ps)

median :: [Double] -> Maybe Double
median xs =
  let v = V.fromList xs
      n = V.length v
      k = quot (n-1) 2
      j = quot n 2
      middle sorted below =
        let a = sorted V.! (k-below)
            b = sorted V.! (j-below)
        in if a == b then a else if a < 0 && b > 0 then (a+b)/2 else a+(b-a)/2
      full () = fmap (\w -> middle w 0) (ordered (V.toList v))
      -- The sample only proposes bounds. Count every value, including ties,
      -- and verify that both central ranks were retained before indexing.
      scan lo hi i below count buf =
        if i == n then
          if below > k || below+count <= j then full ()
          else if lo == hi then Just lo
          else Just (middle (V.fromList (sort (primListSlice buf 0 count))) below)
        else let x = v V.! i
             in if not (finite x) then Nothing
                else if x < lo then scan lo hi (i+1) (below+1) count buf
                else if x > hi then scan lo hi (i+1) below count buf
                else scan lo hi (i+1) below (count+1) (primListPoke buf count x)
  in if n < 4096 then full ()
     else do
       sample <- ordered (V.toList (V.generate 1023 (\i -> v V.! (quot n 1024*(i+1)))))
       scan (sample V.! 483) (sample V.! 539) 0 0 0 (primListAlloc n)

iqr :: [Double] -> Maybe Double
iqr xs = do
  v <- ordered xs
  checked (point v 7 0.75-point v 7 0.25)

mad :: [Double] -> Maybe Double
mad xs = do
  m <- median xs
  d <- median (map (\x -> abs (x-m)) xs)
  checked (1.4826*d)

summary :: [Double] -> Maybe [Double]
summary xs = do
  v <- ordered xs
  m <- mean xs
  let q = point v 7
  return [q 0,q 0.25,q 0.5,m,q 0.75,q 1]

-- Binary searches use half-open intervals. With inclusive=True return
-- the number <= x, otherwise the number strictly below x.
bound :: Bool -> V.Vector Double -> Double -> Int
bound inclusive v x =
  let go a b =
        if a >= b then a
        else let j = a+quot (b-a) 2
                 y = v V.! j
             in if y < x || (inclusive && y == x) then go (j+1) b else go a j
  in go 0 (V.length v)

ecdf :: [Double] -> [Double] -> Maybe [Double]
ecdf xs queries =
  if any isNaN queries then Nothing
  else do
    v <- ordered xs
    return (map (\x -> fromIntegral (bound True v x)/fromIntegral (V.length v)) queries)

ranks :: [Double] -> Maybe [Double]
ranks xs =
  if not (all finite xs) then Nothing
  else if null xs then Just []
  else let n = length xs
           v = V.fromList (sortOn fst (zip xs [0..n-1]))
           end x j = if j == n || fst (v V.! j) /= x then j else end x (j+1)
           fill i j r b = if i == j then b
                          else fill (i+1) j r (primListPoke b (snd (v V.! i)) r)
           go i b =
             if i == n then b
             else let j = end (fst (v V.! i)) (i+1)
                  in go j (fill i j (fromIntegral (i+j+1)/2) b)
       in Just (go 0 (primListAlloc n))

spearman :: [Double] -> [Double] -> Maybe Double
spearman xs ys = do
  a <- ranks xs
  b <- ranks ys
  cor a b

-- Right-closed cells, first cell includes the lowest break (R fuzz=0).
counts :: Int -> (Double -> Int) -> [Double] -> Maybe [Int]
counts n index xs =
  let v = V.fromList xs
      initBuf i b = if i == n then b else initBuf (i+1) (primListPoke b i 0)
      go i b =
        if i == V.length v then Just b
        else let x = v V.! i
                 j = index x
             in if not (finite x) || j < 0 || j >= n then Nothing
                else go (i+1) (primListPoke b j (primPackedAt b j+1))
  in go 0 (initBuf 0 (primListAlloc n))

hist :: [Double] -> [Double] -> Maybe [Int]
hist breaks xs =
  let v = V.fromList breaks
      n = V.length v-1
      index x = if x < v V.! 0 then -1 else max 0 (bound False v x-1)
  in if n < 1 || not (all finite breaks && and (zipWith (<) breaks (tail breaks))) then Nothing
     else counts n index xs

-- Equal widths: arithmetic lookup with an exact check against the generated
-- boundaries. A rounded quotient on a break must not move a sample right.
histogram :: Int -> Double -> Double -> [Double] -> Maybe ([Double],[Int])
histogram n lo hi xs =
  let width = (hi-lo)/fromIntegral n
      inv = 1/width
      edge i = if i == n then hi else lo+fromIntegral i*width
      index x =
        if x >= lo && x <= hi then
          let pos = if finite inv then (x-lo)*inv else (x-lo)/width
              j = min (n-1) (truncate pos :: Int)
          in if j > 0 && x <= edge j then j-1 else if x > edge (j+1) then j+1 else j
        else -1
      -- In this range rounding to the nearest break can only give an
      -- adjacent boundary. Compare with that boundary in the input units.
      nearest x =
        if x >= lo && x <= hi then
          let j = truncate ((x-lo)*inv+0.5) :: Int
          in if j > 0 && x <= lo+fromIntegral j*width then j-1 else j
        else -1
      regular = n <= 16777216 && width >= 2.2250738585072014e-308 &&
                inv >= 2.2250738585072014e-308 && lo+fromIntegral n*width == hi &&
                max (abs lo) (abs hi)*1.0e-12 < width
      offset = lo*inv
      aligned = regular && width <= 1 && andI (f64ToBits width) 4503599627370495 == 0 &&
                abs offset < 1099511627776 && fromIntegral (truncate offset :: Int) == offset
      -- On an aligned binary grid scaling is exact. Round in the binade
      -- whose ulp is one and compare against the original scaled value.
      bias = 6755399441055744
      grid () =
        let v = V.fromList xs
            size = V.length v
            shift = bias-offset
            loop i buf =
              if i == size then
                let b = primListPoke buf 1 (primPackedAt buf 0+primPackedAt buf 1)
                in Just (primListSlice b 1 n)
              else let x = v V.! i
                       t = x*inv
                       z = t+shift
                       j = f64ToBits z-f64ToBits bias
                       k = if t > z-shift then j+1 else j
                   in if x >= lo && x <= hi then
                        loop (i+1) (primListPoke buf k (primPackedAt buf k+1))
                      else Nothing
        in loop 0 (V.toList (V.replicate (n+1) 0))
  in if n <= 0 || n >= quot maxBound 8 || not (all finite [lo,hi,width]) || width <= 0 then Nothing
     else let breaks = V.toList (V.generate (n+1) edge)
          in if not (and (zipWith (<) breaks (tail breaks))) then Nothing
             else do
               h <- if aligned then grid ()
                    else if regular then counts n nearest xs else counts n index xs
               return (breaks,h)

-- Exact Gaussian KDE at caller-supplied points, with bandwidth in data units.
kernelDensity :: Double -> [Double] -> [Double] -> Maybe [Double]
kernelDensity bw xs grid =
  let v = V.fromList xs
      n = V.length v
      at x = reduce n (\i -> normalPDF ((x-v V.! i)/bw))/fromIntegral n/bw
  in if n == 0 || not (finite bw && bw > 0 && all finite xs && all finite grid) then Nothing
     else let ys = map at grid in if all finite ys then Just ys else Nothing

-- Lower whisker, lower hinge, median, upper hinge, upper whisker, outliers.
data Box = Box Double Double Double Double Double [Double] deriving (Eq,Show)

boxplot :: [Double] -> Maybe Box
boxplot xs = do
  v <- ordered xs
  let n = V.length v
      hinge k = blend v (quot k 2) (if even k then 0 else 0.5)
      j = quot (n+3) 2
      a = hinge j
      b = hinge (2*n+2-j)
      span = 1.5*(b-a)
      l = a-span
      h = b+span
      out = filter (\x -> x < l || x > h) xs
  return (Box (v V.! bound False v l) a (hinge (n+1)) b (v V.! (bound True v h-1)) out)
