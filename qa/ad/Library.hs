module Main where
import qualified Numeric.Reverse as R
import qualified Numeric.TensorAD as T
import qualified Numeric.DerivativeIR as D

-- Independent library oracle. No staged code or generated kernel is imported.
main :: Effect [Console] ()
main = withRegion 16777216 $ do
  let first = R.compile 2 [R.Input 0, R.Input 1, R.Mul 0 0, R.Mul 2 1, R.Add 3 0]
      other = R.compile 2 [R.Input 0, R.Input 1, R.Mul 0 0, R.Literal 2,
                           R.Sub 2 3, R.Add 4 1, R.Mul 5 5, R.Add 6 0]
      printGrad tape x y =
        case tape of
          Just graph ->
            case R.valueGradient graph [x,y] of
              Just (v,[dx,dy]) -> do
                printInt (f64ToBits v)
                printInt (f64ToBits dx)
                printInt (f64ToBits dy)
              _ -> panic "invalid sweep"
          _ -> panic "invalid tape"
  printGrad first 2 3
  printGrad first 1 4
  printGrad first (-2) 3
  printGrad first 0 (-1)
  printGrad other 2 3
  printGrad other 1 4
  printGrad other (-2) 3
  printGrad other 0 (-1)
  let ops = [T.OpInput 0, T.OpInput 1, T.OpSub 0 1, T.OpMul 2 2, T.OpSumAxis 0 3]
  case T.compileScalarGraph T.defaultGraphBudget [[2],[]] ops 4 of
    Left err -> panic (T.formatError err)
    Right g ->
      case D.buildGradProgram D.defaultDerivBudget g of
        Left err -> panic (D.formatIRError err)
        Right program -> putStr (D.dumpProgram program)
