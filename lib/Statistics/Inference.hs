-- Classical tests on independent finite observations unless explicitly paired.
module Statistics.Inference
  ( Alternative(..), Result(..), TTest(..), Fit(..), Adjustment(..)
  , tTest, pairedTest, welchTest, pooledTest, corTest, chisqTest
  , independence, anova, regression, predict, pAdjust ) where

import FastPrelude
import Numeric.Stable (checked,finite,compensatedSum)
import Statistics.Distribution (Distribution(..),cdf,survival,upperQuantile)
import qualified Statistics.Sample as S
import Data.List (sortOn,transpose)

data Alternative = TwoSided | Less | Greater deriving (Eq,Show)
-- Statistic, numerator or single df, optional denominator df, p-value.
data Result = Result Double Double (Maybe Double) Double deriving (Eq,Show)
-- Test, estimate, standard error, lower and upper confidence limits.
data TTest = TTest Result Double Double Double Double deriving (Eq,Show)
-- Intercept, slope, residual standard error, R squared, slope test.
data Fit = Fit Double Double Double Double TTest deriving (Eq,Show)
data Adjustment = Bonferroni | Holm | Hochberg | BH | BY deriving (Eq,Show)

studentTest :: Alternative -> Double -> Double -> Maybe Result
studentTest alt df t = do
  let law = Student df
  p <- case alt of
    Less -> cdf law t
    Greater -> survival law t
    TwoSided -> fmap (*2) (survival law (abs t))
  return (Result t df Nothing p)

test :: Alternative -> Double -> Double -> Double -> Double -> Double -> Maybe TTest
test alt level mu df estimate se =
  if not (all finite [level,mu,df,estimate,se]) || level <= 0 || level >= 1 ||
     df <= 0 || se <= 0 then Nothing
  else do
    r <- studentTest alt df ((estimate-mu)/se)
    cv <- upperQuantile (Student df) ((1-level)/(if alt == TwoSided then 2 else 1))
    let lo = if alt == Less then -1/0 else estimate-cv*se
        hi = if alt == Greater then 1/0 else estimate+cv*se
    return (TTest r estimate se lo hi)

tTest :: Alternative -> Double -> Double -> [Double] -> Maybe TTest
tTest alt level mu xs = do
  (m,v) <- S.meanVar xs
  let n = fromIntegral (length xs)
  test alt level mu (n-1) m (sqrt (v/n))

pairedTest :: Alternative -> Double -> Double -> [Double] -> [Double] -> Maybe TTest
pairedTest alt level mu xs ys =
  if length xs /= length ys then Nothing else tTest alt level mu (zipWith (-) xs ys)

twoSample :: Bool -> Alternative -> Double -> Double -> [Double] -> [Double] -> Maybe TTest
twoSample pooled alt level mu xs ys = do
  (a,u) <- S.meanVar xs
  (b,v) <- S.meanVar ys
  let n = fromIntegral (length xs)
      m = fromIntegral (length ys)
      k = n+m-2
      w = ((n-1)/k)*u+((m-1)/k)*v
      se2 = u/n+v/m
      x = (u/n)/se2
      y = (v/m)/se2
      df = 1/(x*x/(n-1)+y*y/(m-1))
  if pooled then test alt level mu k (a-b) (sqrt (w*(1/n+1/m)))
  else test alt level mu df (a-b) (sqrt se2)

welchTest :: Alternative -> Double -> Double -> [Double] -> [Double] -> Maybe TTest
welchTest = twoSample False

pooledTest :: Alternative -> Double -> Double -> [Double] -> [Double] -> Maybe TTest
pooledTest = twoSample True

corTest :: Alternative -> [Double] -> [Double] -> Maybe Result
corTest alt xs ys =
  if length xs < 3 then Nothing
  else do
    r <- S.cor xs ys
    let df = fromIntegral (length xs-2)
    studentTest alt df (r*sqrt (df/((1-r)*(1+r))))

pearson :: Int -> [Double] -> [Double] -> Maybe Result
pearson df obs expected =
  if df < 1 || not (all (\x -> x >= 0 && finite x) obs &&
                    all (\x -> x > 0 && finite x) expected) then Nothing
  else do
    let cell x e = let r = (x-e)/sqrt e in r*r
    q <- checked (compensatedSum (zipWith cell obs expected))
    p <- survival (ChiSquare (fromIntegral df)) q
    return (Result q (fromIntegral df) Nothing p)

-- Expected cell probabilities sum to one. No Yates correction.
chisqTest :: [Double] -> [Double] -> Maybe Result
chisqTest obs ps =
  if length obs /= length ps || not (abs (compensatedSum ps-1) <= 1.0e-12) then Nothing
  else pearson (length obs-1) obs (map (*(compensatedSum obs)) ps)

independence :: [[Double]] -> Maybe Result
independence rows =
  if length rows < 2 || length (head rows) < 2 ||
     not (all (\row -> length row == length (head rows)) rows) then Nothing
  else let rs = map compensatedSum rows
           cs = map compensatedSum (transpose rows)
           total = compensatedSum rs
           expected = concatMap (\r -> map (\c -> r*(c/total)) cs) rs
       in pearson ((length rs-1)*(length cs-1)) (concat rows) expected

-- One-way fixed-effects analysis of variance with unequal group sizes.
anova :: [[Double]] -> Maybe Result
anova groups =
  let n = sum (map length groups)
      k = length groups
      df1 = fromIntegral (k-1)
      df2 = fromIntegral (n-k)
      ss m [] a b = Just (a,b)
      ss m (xs:rest) a b = do
        u <- S.mean xs
        let d = u-m
            sq x = (x-u)*(x-u)
        ss m rest (a+fromIntegral (length xs)*d*d) (b+compensatedSum (map sq xs))
  in if k < 2 || n <= k then Nothing
     else do
       m <- S.mean (concat groups)
       (a,b) <- ss m groups 0 0
       f <- checked ((a/df1)/(b/df2))
       p <- survival (Fisher df1 df2) f
       return (Result f df1 (Just df2) p)

regression :: Double -> [Double] -> [Double] -> Maybe Fit
regression level xs ys =
  if length xs < 3 then Nothing
  else do
    (a,b) <- S.lm xs ys
    (m,v) <- S.meanVar xs
    (u,w) <- S.meanVar ys
    let n = fromIntegral (length xs)
        residual x y = let d = (y-u)-b*(x-m) in d*d
        rss = compensatedSum (zipWith residual xs ys)
    sigma <- checked (sqrt (rss/(n-2)))
    r2 <- checked (1-(rss/(n-1))/w)
    result <- if sigma == 0 && b /= 0 && finite level && level > 0 && level < 1
              then Just (TTest (Result (b/0) (n-2) Nothing 0) b 0 b b)
              else test TwoSided level 0 (n-2) b (sigma/sqrt ((n-1)*v))
    return (Fit a b sigma r2 result)

predict :: Fit -> [Double] -> Maybe [Double]
predict (Fit a b _ _ _) xs =
  let ys = map (\x -> a+b*x) xs in if all finite ys then Just ys else Nothing

-- Restore original order after the monotone step-up/step-down correction.
pAdjust :: Adjustment -> [Double] -> Maybe [Double]
pAdjust method ps =
  let n = length ps
      count = fromIntegral n
      harmonic = compensatedSum (map (\i -> 1/fromIntegral i) [1..n])
      factor k = case method of
        BH -> count/fromIntegral k
        BY -> count*harmonic/fromIntegral k
        _ -> fromIntegral (n-k+1)
      asc = sortOn fst (zip ps [0..n-1])
      down = method == Holm
      loop [] _ _ b = b
      loop ((p,j):xs) i lastP b =
        let v = min 1 (p*factor i)
            q = if down then max v lastP else min v lastP
        in loop xs (if down then i+1 else i-1) q (primListPoke b j q)
  in if not (all (\p -> finite p && p >= 0 && p <= 1) ps) then Nothing
     else if method == Bonferroni then Just (map (\p -> min 1 (count*p)) ps)
     else if n == 0 then Just []
     else if down then Just (loop asc 1 0 (primListAlloc n))
     else Just (loop (reverse asc) n 1 (primListAlloc n))
