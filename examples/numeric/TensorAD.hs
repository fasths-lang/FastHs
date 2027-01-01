-- Standalone numerical example for Numeric.TensorAD (Issues 29 and 30):
-- 1. Differentiate squared residual L(X, W, b, Y) = sum ((X @ W + b - Y)^2).
-- 2. Evaluate forward-mode JVP and reverse-mode VJP on F(x, y) = (x*y, x*x + y).
-- 3. Check adjointness <J v, w> == <v, J^T w> and inspect execution plans.
module Main where

import qualified Data.Tensor as T
import qualified Numeric.TensorAD as TA

main :: Effect [Console] ()
main = withRegion 16777216 $ do
  let require (Right x) = x
      require (Left err) = panic (TA.formatError err)
      showDoubles xs =
        let go ys first acc =
              case ys of
                [] -> acc <> "]"
                (z:zs) ->
                  let sep = if first then "" else ", "
                  in go zs False (acc <> sep <> showDouble z)
        in go xs True "["
  -- Part 1: Dense matrix squared-error objective
  let gLoss = require $ do
        let b0 = TA.emptyBuilder TA.defaultGraphBudget
        (x, b1) <- TA.addInput [2, 2] b0
        (w, b2) <- TA.addInput [2, 1] b1
        (bias, b3) <- TA.addInput [1] b2
        (y, b4) <- TA.addInput [2, 1] b3
        (xw, b5) <- TA.addMatMul x w b4
        (xwb, b6) <- TA.addAdd xw bias b5
        (diff, b7) <- TA.addSub xwb y b6
        (sq, b8) <- TA.addMul diff diff b7
        (loss, b9) <- TA.addSumAll sq b8
        TA.finishScalarGraph loss b9
      xT = require (TA.tensorFromList [2, 2] [1, 2, 3, 4])
      wT = require (TA.tensorFromList [2, 1] [2, 1])
      bT = require (TA.tensorFromList [1] [1])
      yT = require (TA.tensorFromList [2, 1] [0, 0])
      (lossVal, gs) = require (TA.valueGradient gLoss [xT, wT, bT, yT])
      dX = gs !! 0
      dW = gs !! 1
      db = gs !! 2
      dY = gs !! 3
  putStrLn ("loss = " <> showDouble lossVal)
  putStrLn ("dX   = " <> showDoubles (T.values dX))
  putStrLn ("dW   = " <> showDoubles (T.values dW))
  putStrLn ("db   = " <> showDoubles (T.values db))
  putStrLn ("dY   = " <> showDoubles (T.values dY))

  -- Part 2: JVP and VJP on F(x, y) = (x*y, x*x + y) at (2, 3)
  let gF = require $ do
        let b0 = TA.emptyBuilder TA.defaultGraphBudget
        (x, b1) <- TA.addInput [] b0
        (y, b2) <- TA.addInput [] b1
        (xy, b3) <- TA.addMul x y b2
        (xx, b4) <- TA.addMul x x b3
        (xxy, b5) <- TA.addAdd xx y b4
        TA.finishGraph [xy, xxy] b5
      pt = [TA.scalarTensor 2, TA.scalarTensor 3]
      vSeed = [TA.scalarTensor 1, TA.scalarTensor (-2)]
      wSeed = [TA.scalarTensor 2, TA.scalarTensor (-1)]
      (fVals, jv) = require (TA.jvp gF pt vSeed)
      (_, jtw) = require (TA.vjp gF pt wSeed)
      lhs = require (TA.tensorListDot jv wSeed)
      rhs = require (TA.tensorListDot vSeed jtw)
      pJ = TA.jvpPlan gF
      pV = TA.vjpPlan gF
  putStrLn ("F(2,3)          = " <> showDoubles (map (head . T.values) fVals))
  putStrLn ("J(1,-2)         = " <> showDoubles (map (head . T.values) jv))
  putStrLn ("J^T(2,-1)       = " <> showDoubles (map (head . T.values) jtw))
  putStrLn ("dot(Jv,w)       = " <> showDouble lhs)
  putStrLn ("dot(v,J^T w)    = " <> showDouble rhs)
  putStrLn ("jvp scratch (B) = " <> showInt (TA.planScratchBytes pJ))
  putStrLn ("vjp scratch (B) = " <> showInt (TA.planScratchBytes pV))
