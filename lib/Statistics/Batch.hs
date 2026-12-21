-- Optional native path. Link native/statistics/kernels.c and keep each immutable
-- column inside its allocating region. Reductions need only five scratch words.
module Statistics.Batch
  ( Column, generate, fromList, toList, size, at, meanVar, paired
  , cor, lm, median, hist, dnorm, pnorm, upperNormal ) where

import FastPrelude
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Ptr (Ptr,ptrToAddr)
import Numeric.Stable (finite)
import qualified Statistics.Distribution as D
import qualified Statistics.Sample as S
import qualified Data.Vector as V

foreign import ccall "fhs_stats_reduce" reduce :: Int -> Int -> Int -> Int -> IO Int
foreign import ccall "fhs_stats_normal" normal :: Int -> Int -> Int -> Int -> Int -> Int -> IO Int
foreign import ccall "fhs_stats_hist" bins :: Int -> Int -> Int -> Int -> Int -> Int -> IO Int
foreign import ccall "fhs_stats_median" selectMedian :: Int -> Int -> Int -> Int -> IO Int

data Column = Column Int (Ptr Double)

size :: Column -> Int
size (Column n _) = n

word :: Int -> Int -> World -> Double
word base i w = f64FromBits (primPeekI64 (base+8*i) w)

generate :: Int -> (Int -> Double) -> IO Column
generate n f =
  if n < 0 || n >= quot maxBound 8 then panic "invalid statistical column length"
  else do
    p <- mallocBytes (8*n)
    let base = ptrToAddr p
        fill i w =
          if i >= n then ()
          else let _ = primPokeI64 (base+8*i) (f64ToBits (f i)) w
               in fill (i+1) w
    IO (fill 0)
    return (Column n p)

fromList :: [Double] -> IO Column
fromList xs =
  let v = V.fromList xs in generate (V.length v) (\i -> v V.! i)

toList :: Column -> IO [Double]
toList (Column n p) =
  let go i b w = if i >= n then b else go (i+1) (primListPoke b i (word (ptrToAddr p) i w)) w
  in if n == 0 then return [] else IO (go 0 (primListAlloc n))

at :: Column -> Int -> IO (Maybe Double)
at (Column n p) i =
  if i < 0 || i >= n then return Nothing else IO (\w -> Just (word (ptrToAddr p) i w))

measure :: Column -> Int -> IO (Maybe (Double,Double,Double,Double,Double))
measure (Column n p) y =
  if n < 2 then return Nothing
  else do
    dest <- mallocBytes 40
    let addr = ptrToAddr dest
    ok <- reduce (ptrToAddr p) y n addr
    if ok == 0 then return Nothing
    else IO (\w -> let rd i = word addr i w in Just (rd 0,rd 1,rd 2,rd 3,rd 4))

meanVar :: Column -> IO (Maybe (Double,Double))
meanVar xs = do
  result <- measure xs 0
  return (fmap (\(x,_,v,_,_) -> (x,v)) result)

-- x and y means, sample variances and covariance.
paired :: Column -> Column -> IO (Maybe (Double,Double,Double,Double,Double))
paired x (Column n p) =
  if size x /= n then return Nothing else measure x (ptrToAddr p)

cor :: Column -> Column -> IO (Maybe Double)
cor xs ys = do
  result <- paired xs ys
  case result of
    Just (_,_,a,b,c) | a > 0 && b > 0 -> return (Just (min 1 (max (-1) (c/sqrt a/sqrt b))))
    _ -> return Nothing

lm :: Column -> Column -> IO (Maybe (Double,Double))
lm xs ys = do
  result <- paired xs ys
  case result of
    Just (x,y,a,_,c) | a > 0 ->
      let slope = c/a
          intercept = y-x*slope
      in return (if finite slope && finite intercept then Just (intercept,slope) else Nothing)
    _ -> return Nothing

median :: Column -> IO (Maybe Double)
median x@(Column n p) =
  if n == 0 then return Nothing
  else do
    tmp <- mallocBytes (n*8)
    dest <- mallocBytes 8
    ok <- selectMedian (ptrToAddr p) n (ptrToAddr tmp) (ptrToAddr dest)
    if ok == 1 then IO (\w -> Just (word (ptrToAddr dest) 0 w))
    else fmap S.median (toList x)

hist :: Column -> Int -> Double -> Double -> IO (Maybe [Int])
hist (Column n p) k lo hi =
  if k <= 0 || k >= quot maxBound 8-1 then return Nothing
  else do
    dest <- mallocBytes ((k+1)*8)
    let addr = ptrToAddr dest
        go i b w =
          if i >= k then Just b
          else go (i+1) (primListPoke b i (primPeekI64 (addr+8*(i+1)) w)) w
    ok <- bins (ptrToAddr p) n (f64ToBits lo) (f64ToBits hi) k addr
    if ok == 1 then IO (go 0 (primListAlloc k)) else return Nothing

apply :: Int -> Column -> Double -> Double -> IO (Maybe Column)
apply mode (Column n p) m s =
  if not (finite m && finite s && s > 0) then return Nothing
  else do
    out <- mallocBytes (8*n)
    let src = ptrToAddr p
        dst = ptrToAddr out
        law = D.Normal m s
        scalar = case mode of
          0 -> D.density law
          1 -> D.cdf law
          _ -> D.survival law
        go i w =
          if i == n then Just (Column n out)
          else let count = unIO (normal (src+8*i) (n-i) (f64ToBits m) (f64ToBits s) mode (dst+8*i)) w
                   j = i+count
               in if j == n then Just (Column n out)
                  else case scalar (word src j w) of
                    Nothing -> Nothing
                    Just z -> let _ = primPokeI64 (dst+8*j) (f64ToBits z) w in go (j+1) w
    IO (go 0)

dnorm :: Column -> Double -> Double -> IO (Maybe Column)
dnorm = apply 0

pnorm :: Column -> Double -> Double -> IO (Maybe Column)
pnorm = apply 1

upperNormal :: Column -> Double -> Double -> IO (Maybe Column)
upperNormal = apply 2
