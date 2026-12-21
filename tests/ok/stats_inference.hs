module Main where
import Statistics.Inference
import Data.Maybe (fromJust,isNothing)

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "inference regression"

near :: Double -> Double -> Bool
near a b = abs (a-b) < 1.0e-11

pval :: Result -> Double
pval (Result _ _ _ p) = p

tp :: Maybe TTest -> Double
tp (Just (TTest r _ _ _ _)) = pval r
tp _ = -1

main :: IO ()
main = withRegion 67108864 $ do
  let x = [1,2,3,4,5]
      y = [3,8,6,12,11]
  check (near (tp (tTest TwoSided 0.95 1 x)) 0.04742065558431962 &&
         near (tp (welchTest TwoSided 0.95 0 x y)) 0.0349003862528738 &&
         near (tp (pairedTest TwoSided 0.95 0 x y)) 0.01030476361562764 &&
         near (tp (pooledTest TwoSided 0.95 0 x y)) 0.02337429663394063)
  check (near (pval (fromJust (corTest TwoSided x y))) 0.06111416919489399 &&
         near (pval (fromJust (chisqTest [2,4,6] [1/3,1/3,1/3]))) 0.3678794411714423 &&
         near (pval (fromJust (independence [[1,2],[4,9]]))) 0.9311749148236653 &&
         near (pval (fromJust (anova [x,y,map (*2) x]))) 0.05763751672385915)
  let fit@(Fit a b s r t) = fromJust (regression 0.95 x y)
  let (Fit _ _ exact score test) = fromJust (regression 0.95 x x)
  check (exact == 0 && score == 1 && tp (Just test) == 0)
  check (a == 2 && b == 2 && near s 2.160246899469 && near r (40/54) &&
         near (tp (Just t)) 0.06111416919489399 && predict fit [3,4] == Just [8,10])
  check (and (zipWith near (fromJust (pAdjust BH [0.2,0.01,0.4,0.03])) [0.8/3,0.04,0.4,0.06]) &&
         pAdjust Holm [0.5,0.5,0.1] == Just [1,1,0.1*3])
  check (isNothing (pairedTest Less 0.95 0 [1,2] [3]) && isNothing (tTest Less 0.95 0 [1,1]) &&
         isNothing (independence [[1,2],[1]]) && isNothing (pAdjust BY [0,1.1]) &&
         isNothing (anova [x,[]]) && isNothing (chisqTest [1,1] [0.4,0.4]))
