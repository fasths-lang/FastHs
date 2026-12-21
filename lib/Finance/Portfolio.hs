-- Fully invested mean-variance portfolios. Negative weights are allowed.
module Finance.Portfolio (expectedReturn, minimumVariance, targetReturn, riskContributions) where

import FastPrelude
import qualified Data.Matrix as M
import qualified Numeric.LinearAlgebra as L
import Numeric.Stable

expectedReturn :: [Double] -> [Double] -> Maybe Double
expectedReturn weights means = if null weights then Nothing else L.dot weights means

-- Reject a non-positive-definite covariance matrix. Solve the systems
-- directly so constructing an explicit inverse is unnecessary.
minimumVariance :: M.Matrix -> Maybe [Double]
minimumVariance cov = case L.cholesky cov of
  Nothing -> Nothing
  Just _ -> case L.solve cov (replicate (M.rows cov) 1.0) of
    Nothing -> Nothing
    Just v ->
      let total = compensatedSum v
          w = map (\x -> x/total) v
      in if total > 0 && finite total && all finite w then Just w else Nothing

targetReturn :: M.Matrix -> [Double] -> Double -> Maybe [Double]
targetReturn cov means target =
  let n = M.rows cov
  in if n < 2 || length means /= n || not (finite target && all finite means) then Nothing
     else case L.cholesky cov of
       Nothing -> Nothing
       Just _ ->
         let ones = replicate n 1.0
         in case (L.solve cov ones,L.solve cov means) of
           (Just u,Just v) ->
             let a = compensatedSum u
                 b = compensatedSum v
                 c = compensatedSum (zipWith (*) means v)
                 det = a*c-b*b
             in if det <= 1.0e-14 * a*c || not (finite det) then Nothing
                else let x = (c-b*target)/det
                         y = (a*target-b)/det
                         w = zipWith (\s t -> x*s+y*t) u v
                     in if all finite w then Just w else Nothing
           _ -> Nothing

-- Contributions add up to portfolio volatility, not variance.
riskContributions :: M.Matrix -> [Double] -> Maybe [Double]
riskContributions cov weights =
  if M.rows cov /= M.columns cov then Nothing
  else case L.matVec cov weights of
    Nothing -> Nothing
    Just v ->
      let parts = zipWith (*) weights v
          total = compensatedSum parts
      in if total > 0 && finite total then
           let xs = map (\x -> x/sqrt total) parts in if all finite xs then Just xs else Nothing
         else Nothing
