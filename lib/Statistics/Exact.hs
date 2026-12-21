-- Integer generating functions for the two untied Wilcoxon null laws.
-- Build once per sample size and reuse the cumulative counts for every query.
module Statistics.Exact
  ( RankLaw, signrank, wilcox, mass, cdf, survival, quantile, sample
  , dmultinom, logMultinom, rmultinom, fisherTest, binomTest ) where

import FastPrelude
import qualified Data.Vector as V
import Numeric.Stable (finite,compensatedSum)
import qualified Statistics.Distribution as D
import Statistics.Inference (Alternative(..))
import Crypto.Random (StdGen)
import Numeric.Distribution (uniformOpen)
import Math.Special (logGamma)

data RankLaw = RankLaw Int Int [Int]

-- Coefficients indexed 0..high. A backward sweep multiplies by
-- (1 + sign*z^shift); a forward sweep divides by (1-z^shift).
polynomial :: Bool -> Int -> Int -> RankLaw
polynomial signed m n =
  let high = if signed then quot (m*(m+1)) 2 else m*n
      get = primPackedAt
      multiply shift sign i b =
        if i < shift then b
        else multiply shift sign (i-1) (primListPoke b i (get b i+sign*get b (i-shift)))
      divide shift i b =
        if i > high then b
        else divide shift (i+1) (primListPoke b i (get b i+get b (i-shift)))
      factor j b =
        if j > m then divide 1 1 b
        else if signed then factor (j+1) (multiply j 1 high b)
        else factor (j+1) (divide j j (multiply (n+j) (-1) high b))
      clear i b = if i > high then b else clear (i+1) (primListPoke b i 0)
      sums = factor 1 (primListPoke (clear 1 (primListAlloc (high+1))) 0 1)
  in RankLaw high (get sums high) sums

signrank :: Int -> Maybe RankLaw
signrank n = if n > 0 && n <= 62 then Just (polynomial True n 0) else Nothing

wilcox :: Int -> Int -> Maybe RankLaw
wilcox m n =
  if m <= 0 || n <= 0 || m > 66-n then Nothing
  else Just (polynomial False (min m n) (max m n))

below :: RankLaw -> Int -> Int
below (RankLaw h total sums) x =
  if x < 0 then 0 else if x >= h then total else primPackedAt sums x

mass :: RankLaw -> Int -> Double
mass d@(RankLaw h total _) x =
  if x < 0 || x > h then 0 else fromIntegral (below d x-below d (x-1))/fromIntegral total

cdf :: RankLaw -> Int -> Double
cdf d@(RankLaw _ total _) x = fromIntegral (below d x)/fromIntegral total

survival :: RankLaw -> Int -> Double
survival d@(RankLaw _ total _) x = fromIntegral (total-below d x)/fromIntegral total

quantile :: RankLaw -> Double -> Maybe Int
quantile d@(RankLaw h _ _) p =
  let search a b =
        let k = quot (a+b) 2
        in if a == b then a else if cdf d k >= p then search a k else search (k+1) b
  in if not (finite p) || p < 0 || p > 1 then Nothing
     else Just (if p == 1 then h else search 0 h)

sample :: RankLaw -> StdGen -> (Int,StdGen)
sample d g =
  let (p,h) = uniformOpen g
  in case quantile d p of
    Just x -> (x,h)
    Nothing -> panic "invalid uniform draw"

normalize :: [Double] -> Maybe [Double]
normalize ps =
  let s = compensatedSum ps
  in if not (all (\p -> finite p && p >= 0) ps && finite s && s > 0) then Nothing
     else Just (map (/s) ps)

logMultinom :: [Int] -> [Double] -> Maybe Double
logMultinom counts weights =
  let go [] [] n a = do
        l <- logGamma (fromIntegral n+1)
        return (min 0 (l+a))
      go (k:ks) (p:ps) n a =
        if k < 0 || k > 9007199254740991-n then Nothing
        else if k == 0 then go ks ps n a
        else case logGamma (fromIntegral k+1) of
          Nothing -> Nothing
          Just l -> go ks ps (n+k) (a+fromIntegral k*log p-l)
      go _ _ _ _ = Nothing
  in normalize weights >>= (\ps -> go counts ps 0 0)

dmultinom :: [Int] -> [Double] -> Maybe Double
dmultinom counts weights = fmap exp (logMultinom counts weights)

rmultinom :: Int -> [Double] -> StdGen -> Maybe ([Int],StdGen)
rmultinom n weights seed =
  if n < 0 then Nothing
  else do
    ps <- normalize weights
    let v = V.fromList (tail (scanl (+) 0 ps))
        size = V.length v
        locate p a b =
          let j = quot (a+b) 2
          in if a == b then a else if v V.! j > p then locate p a j else locate p (j+1) b
        clear i b = if i == size then b else clear (i+1) (primListPoke b i 0)
        draw i g b =
          if i == n then (b,g)
          else let (u,h) = uniformOpen g
                   k = locate (u*(v V.! (size-1))) 0 (size-1)
               in draw (i+1) h (primListPoke b k (primPackedAt b k+1))
    return (draw 0 seed (clear 0 (primListAlloc size)))

-- Two-sided p-values include every table no more probable than the
-- observation. One-sided p-values include the observed mass itself.
exactTest :: Alternative -> D.Distribution -> Int -> Int -> Int -> Maybe Double
exactTest alt d lo hi k = case alt of
  Less -> D.cdf d (fromIntegral k)
  Greater -> D.survival d (fromIntegral k-1)
  TwoSided -> do
    observed <- D.logDensity d (fromIntegral k)
    let go i s =
          if i > hi then Just (min 1 s)
          else case D.logDensity d (fromIntegral i) of
            Nothing -> Nothing
            Just l -> go (i+1) (if l <= observed+1.0e-7 then s+exp l else s)
    go lo 0

binomTest :: Alternative -> Int -> Int -> Double -> Maybe Double
binomTest alt successes size p =
  if size < 1 || successes < 0 || successes > size || size > 9007199254740991 then Nothing
  else exactTest alt (D.Binomial size p) 0 size successes

-- 2x2 counts in row order, conditional on the observed margins.
fisherTest :: Alternative -> Int -> Int -> Int -> Int -> Maybe Double
fisherTest alt a b c d =
  if not (all (\x -> x >= 0 && x <= 2251799813685247) [a,b,c,d]) then Nothing
  else exactTest alt (D.Hypergeometric (a+c) (b+d) (a+b)) (max 0 (a-d)) (min (a+c) (a+b)) a
