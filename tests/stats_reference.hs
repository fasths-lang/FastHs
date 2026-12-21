module Main where
import qualified Statistics.Distribution as D
import qualified Statistics.Sample as S
import Statistics.Inference
import Data.Maybe (fromJust)

law :: Int -> Double -> Double -> Double -> D.Distribution
law i a b c = case i of
  0 -> D.Normal a b
  1 -> D.LogNormal a b
  2 -> D.Uniform a b
  3 -> D.Exponential a
  4 -> D.Logistic a b
  5 -> D.Cauchy a b
  6 -> D.Weibull a b
  7 -> D.Gamma a b
  8 -> D.ChiSquare a
  9 -> D.Beta a b
  10 -> D.Student a
  11 -> D.Fisher a b
  12 -> D.Poisson a
  13 -> D.Binomial (round a) b
  14 -> D.Geometric a
  15 -> D.NegBinomial a b
  _ -> D.Hypergeometric (round a) (round b) (round c)

probe :: IO ()
probe = do
  i <- readInt
  a <- readDouble
  b <- readDouble
  c <- readDouble
  x <- readDouble
  p <- readDouble
  let d = law i a b c
  mapM_ (\z -> printDouble (case z of { Just t -> t; Nothing -> 0/0 }))
    [D.density d x,D.logDensity d x,D.cdf d x,D.survival d x,D.quantile d p,D.upperQuantile d p]

result :: Result -> [Double]
result (Result t df _ p) = [t,df,p]

stats :: TTest -> [Double]
stats (TTest r _ se lo hi) = result r ++ [se,lo,hi]

series :: IO ()
series = do
  n <- readInt
  let readN i xs = if i == 0 then return (reverse xs) else do
        x <- readDouble
        readN (i-1) (x:xs)
  xs <- readN n []
  ys <- readN n []
  let ps = [0,0.01,0.1,0.15,0.25,0.3,0.5,0.75,0.875,0.9,1]
      (S.Box a b c d e _) = fromJust (S.boxplot xs)
      (Fit u v s r t) = fromJust (regression 0.95 xs ys)
      printAll = mapM_ printDouble
  mapM_ (\i -> printAll (fromJust (S.quantiles i ps xs))) [1..9]
  printAll [a,b,c,d,e]
  printAll (fromJust (S.ranks xs))
  printAll (fromJust (S.ecdf xs ys))
  printAll (fromJust (S.kernelDensity 0.7 xs [0,1,2]))
  printAll (map fromJust [S.mean xs,S.variance xs,S.mad xs,S.iqr xs,S.covariance xs ys,
                           S.cor xs ys,S.spearman xs ys])
  printAll [u,v,s,r]
  printAll (stats t)
  mapM_ (printAll . stats . fromJust)
    [tTest TwoSided 0.95 0 xs,pairedTest Less 0.9 1 xs ys,welchTest Greater 0.95 0 xs ys,
     pooledTest TwoSided 0.99 0 xs ys]
  mapM_ (\m -> printAll (fromJust (pAdjust m ps))) [Bonferroni,Holm,Hochberg,BH,BY]

main :: IO ()
main = withRegion 134217728 $ do
  n <- readInt
  m <- readInt
  let go i = if i == 0 then return () else withRegion 16777216 probe >> go (i-1)
      samples j = if j == 0 then return () else withRegion 33554432 series >> samples (j-1)
  go n
  samples m
