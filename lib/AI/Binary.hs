-- Scalar binary classification from logits, with hard labels.
module AI.Binary (sigmoid, logLoss, logLossGrad) where

import FastPrelude
import Numeric.Stable (logAddExp)

sigmoid :: Double -> Double
sigmoid z =
  let q = exp (negate (abs z))
  in if z < 0 then q / (1+q) else 1 / (1+q)

logLoss :: Bool -> Double -> Double
logLoss label z = logAddExp 0 (if label then negate z else z)

-- Avoid subtracting a saturated probability from one.
logLossGrad :: Bool -> Double -> Double
logLossGrad label z = if label then negate (sigmoid (negate z)) else sigmoid z
