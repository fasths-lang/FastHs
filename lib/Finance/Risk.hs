-- Return samples use fractional changes. Historical tail metrics take
-- losses (positive numbers denote losses), with no annualization.
module Finance.Risk
  ( returns, logReturns, annualVolatility, sharpe, beta, maxDrawdown
  , historicalVaR, expectedShortfall, portfolioVariance ) where

import FastPrelude
import Data.List (sort)
import Numeric.Stable
import qualified Numeric.Statistics as S
import qualified Numeric.LinearAlgebra as L
import qualified Data.Matrix as M

changes :: (Double -> Double -> Double) -> [Double] -> Maybe [Double]
changes _ [] = Nothing
changes f xs =
  if not (all (\x -> finite x && x > 0) xs) then Nothing
  else let ys = zipWith f xs (tail xs)
       in if all finite ys then Just ys else Nothing

returns :: [Double] -> Maybe [Double]
returns = changes (\x y -> (y-x)/x)

logReturns :: [Double] -> Maybe [Double]
logReturns = changes (\x y -> if abs (y-x) < 0.5*x then log1p ((y-x)/x) else log y-log x)

annualVolatility :: Int -> [Double] -> Maybe Double
annualVolatility periods xs =
  case S.stddev xs of
    Just sigma | periods > 0 -> checked (sigma*sqrt (fromIntegral periods))
    _ -> Nothing

-- Risk-free return per sample, then annualize by sqrt(periods).
sharpe :: Int -> Double -> [Double] -> Maybe Double
sharpe periods riskFree xs =
  let stats = S.moments xs
  in case (S.average stats,S.sampleVariance stats) of
    (Just m,Just v) | periods > 0 && v > 0 ->
      checked ((m-riskFree)/sqrt v*sqrt (fromIntegral periods))
    _ -> Nothing

beta :: [Double] -> [Double] -> Maybe Double
beta asset benchmark = fmap snd (S.linearFit benchmark asset)

-- Peak to subsequent trough as a non-negative fraction of peak NAV.
maxDrawdown :: [Double] -> Maybe Double
maxDrawdown [] = Nothing
maxDrawdown nav@(first:_) =
  let step (peak,loss) x =
        let top = max peak x
        in (top,max loss ((top-x)/top))
  in if first <= 0 || not (all (\x -> x >= 0 && finite x) nav) then Nothing
     else Just (snd (foldl step (first,0) nav))

-- Empirical inverse CDF, and average of the worst (1-confidence) mass,
-- splitting a boundary observation if necessary.
historicalVaR :: Double -> [Double] -> Maybe Double
historicalVaR p losses =
  if null losses || not (p > 0 && p < 1 && all finite losses) then Nothing
  else let k = ceiling (p*fromIntegral (length losses)) :: Int
       in Just (sort losses !! (k-1))

expectedShortfall :: Double -> [Double] -> Maybe Double
expectedShortfall p losses =
  if null losses || not (p > 0 && p < 1 && all finite losses) then Nothing
  else let xs = reverse (sort losses)
           mass = (1-p)*fromIntegral (length xs)
           k = floor mass :: Int
           frac = mass-fromIntegral k
           extra = if frac > 0 then (xs !! k)*frac else 0
       in if k == 0 then Just (head xs) else checked ((compensatedSum (take k xs)+extra)/mass)

-- Caller supplies the covariance matrix in the same order as weights.
portfolioVariance :: M.Matrix -> [Double] -> Maybe Double
portfolioVariance cov weights =
  if null weights || M.rows cov /= M.columns cov then Nothing
  else case L.matVec cov weights of
    Just v -> case L.dot weights v of
      Just z | z >= 0 -> Just z
      _ -> Nothing
    _ -> Nothing
