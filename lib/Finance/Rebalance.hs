-- Convex mean-variance rebalancing, with a uniform gross leverage cap,
-- per-asset position and trade limits, and proportional transaction costs.
module Finance.Rebalance (Limit(..), optimize) where

import FastPrelude
import Numeric.Stable
import qualified Data.Matrix as M
import qualified Numeric.LinearAlgebra as L

-- Previous weight, minimum, maximum, maximum absolute change, fee per
-- unit of weight traded. The fee is a penalty in the objective.
data Limit = Limit Double Double Double Double Double

data Term = Term Double Double Double Double Double

-- Minimize (w-z)^2/2 + fee*abs(w-old) inside the effective interval.
prox :: Term -> Double -> Double
prox (Term z old lo hi fee) lambda =
  let v = z-lambda
      w = if v-old > fee then v-fee else if v-old < negate fee then v+fee else old
  in min hi (max lo w)

-- The budget multiplier is monotone. If gross leverage binds, total
-- longs and total shorts are fixed separately. Both books shrink from
-- the budget-only solution, so an asset cannot enter both books.
project :: [Term] -> Double -> Maybe [Double]
project terms gross =
  let radius (Term z old l h c) = abs z+abs old+abs l+abs h+c+1
      r = maximum (map radius terms)
      find book target lo hi k =
        let mid = lo*0.5+hi*0.5
            total = foldl (\s t -> s+book (prox t mid)) 0 terms
        in if k == 0 || mid == lo || mid == hi || total == target then mid
           else if total > target then find book target mid hi (k-1)
           else find book target lo mid (k-1)
      budget = find (\x -> x) 1 (negate r) r 80
      weights = map (\t -> prox t budget) terms
      exposure xs = compensatedSum (map abs xs)
      accept xs =
        if abs (compensatedSum xs-1) <= 1.0e-12 && exposure xs <= gross+1.0e-12 && all finite xs
        then Just xs else Nothing
  in if not (finite r) then Nothing
     else if exposure weights <= gross then accept weights
     else let long = find (max 0) (0.5+0.5*gross) budget r 80
              short = find (min 0) (0.5-0.5*gross) (negate r) budget 80
          in accept (map (\t -> max 0 (prox t long)+min 0 (prox t short)) terms)

validLimit :: Limit -> Bool
validLimit (Limit old lo hi trade fee) =
  all finite [old,lo,hi,trade,fee] && trade >= 0 && fee >= 0 &&
  max lo (old-trade) <= min hi (old+trade)

-- Minimize 0.5*w'Cov*w - alpha'w + sum fee_i |w_i-old_i|.
-- The step uses an upper bound on the largest eigenvalue of Cov.
optimize :: M.Matrix -> [Double] -> [Limit] -> Double -> Double -> Int -> Maybe [Double]
optimize cov alpha limits gross tol iterations =
  let n = M.rows cov
      step = maximum (map (\i -> sum (map (\j -> abs (M.at cov i j)) [0..n-1])) [0..n-1])
      previous (Limit w _ _ _ _) = w
      term (Limit old lo hi trade fee) z =
        Term z old (max lo (old-trade)) (min hi (old+trade)) (fee/step)
      go x left =
        if left <= 0 then Nothing
        else case L.matVec cov x of
          Nothing -> Nothing
          Just risk ->
            let gradient = zipWith (-) risk alpha
                z = zipWith (\w g -> w-g/step) x gradient
            in if not (all finite z) then Nothing
               else case project (zipWith term limits z) gross of
                 Nothing -> Nothing
                 Just y ->
                   let delta = maximum (zipWith (\u v -> abs (u-v)) x y)
                   in if delta <= tol then Just y else go y (left-1)
  in if n <= 0 || M.columns cov /= n || length alpha /= n || length limits /= n ||
        gross < 1 || tol <= 0 || iterations <= 0 || not (finite tol && finite gross && all finite alpha) ||
        not (all validLimit limits) then Nothing
     else case L.cholesky cov of
       Nothing -> Nothing
       Just _ -> if step > 0 && finite step then go (map previous limits) iterations else Nothing
