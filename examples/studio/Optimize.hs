-- One model for evaluation and reverse differentiation.
module Main where
import Numeric.Reverse
import Numeric.QuasiNewton (minimizeTape)

objective :: Num a => [a] -> a
objective xs =
  let x = head xs
      y = last xs
      a = 1-x
      b = y-x*x
  in a*a+100*b*b

main :: IO ()
main = withRegion 16777216 $ do
  let initial = [-1.2,1] :: [Double]
  printDouble (objective initial)
  case compileFunction 2 64 objective of
    Nothing -> panic "cannot trace objective"
    Just t -> do
      case valueGradient t initial of
        Just (_,[gx,gy]) -> printDouble gx >> printDouble gy
        _ -> panic "invalid initial gradient"
      case minimizeTape t initial 1.0e-7 150 7 of
        Just ([x,y],value) -> printDouble x >> printDouble y >> printDouble value
        _ -> panic "did not converge"
