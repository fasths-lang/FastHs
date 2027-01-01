-- Standalone numerical example for Numeric.DerivativeIR (Issue 31):
-- 1. Build one gradient program for f(x, y) = x*x*y + x, inspect its
--    deterministic IR dump, and evaluate it at (2, 3) and (1, 4) without rebuilding.
-- 2. Build a reusable VJP program for a dense matrix squared residual, inspect
--    its explicit transposes and broadcast reductions, and evaluate with
--    independent primal and cotangent seed bindings.
module Main where

import qualified Data.Tensor as T
import qualified Numeric.DerivativeIR as IR
import qualified Numeric.TensorAD as TA

main :: Effect [Console] ()
main = withRegion 16777216 $ do
  let requireIR (Right x) = x
      requireIR (Left err) = panic (IR.formatIRError err)
      requireTA (Right x) = x
      requireTA (Left err) = panic (TA.formatError err)
      showDoubles xs =
        let go ys first acc =
              case ys of
                [] -> acc <> "]"
                (z:zs) ->
                  let sep = if first then "" else ", "
                  in go zs False (acc <> sep <> showDouble z)
        in go xs True "["
  -- Part 1: Scalar gradient program for f(x, y) = x*x*y + x
  let f xs = let x = head xs; y = last xs in x * x * y + x
      prog = requireIR (IR.compileScalarGrad IR.defaultDerivBudget 2 f)
      (v1, g1) = requireIR (IR.evalGradProgram prog [TA.scalarTensor 2, TA.scalarTensor 3])
      (v2, g2) = requireIR (IR.evalGradProgram prog [TA.scalarTensor 1, TA.scalarTensor 4])
  putStr (IR.dumpProgram prog)
  putStrLn ("at (2,3): f=" <> showDouble v1 <> " grad=" <> showDoubles (map (head . T.values) g1))
  putStrLn ("at (1,4): f=" <> showDouble v2 <> " grad=" <> showDoubles (map (head . T.values) g2))

  -- Part 2: Tensor VJP program for sum((X @ W + b - Y)^2)
  let gLoss = requireTA $ do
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
      vjpProg = requireIR (IR.buildVJPProgram IR.defaultDerivBudget gLoss)
      ins = [ requireTA (TA.tensorFromList [2, 2] [1, 2, 3, 4])
            , requireTA (TA.tensorFromList [2, 1] [2, 1])
            , requireTA (TA.tensorFromList [1] [1])
            , requireTA (TA.tensorFromList [2, 1] [0, 0]) ]
      ([l1], gs1) = requireIR (IR.evalVJPProgram vjpProg ins [TA.scalarTensor 1.0])
      ([l2], gs2) = requireIR (IR.evalVJPProgram vjpProg ins [TA.scalarTensor 0.5])
  putStr (IR.dumpProgram vjpProg)
  putStrLn ("seed=1.0: loss=" <> showDouble (head (T.values l1)) <> " dW=" <> showDoubles (T.values (gs1 !! 1)))
  putStrLn ("seed=0.5: loss=" <> showDouble (head (T.values l2)) <> " dW=" <> showDoubles (T.values (gs2 !! 1)))
