module Main where
import Numeric.Reverse
import Numeric.QuasiNewton
import Data.Maybe (isNothing)

main :: IO ()
main = withRegion 16777216 $ do
  let nodes = [Input 0,Input 1,Literal 1,Literal 100,Sub 2 0,Mul 0 0,Sub 1 5,
               Mul 4 4,Mul 6 6,Mul 3 8,Add 7 9]
  case compile 2 nodes of
    Nothing -> panic "invalid graph"
    Just t -> do
      case minimizeTape t [-1.2,1] 1.0e-7 150 7 of
        Just ([x,y],z) -> if abs (x-1)+abs (y-1) < 1.0e-6 && z < 1.0e-12 then printInt 1 else panic "solution"
        _ -> panic "lbfgs"
      if isNothing (minimizeTape t [-1.2,1] 1.0e-7 1 7) &&
         isNothing (lbfgs (\_ -> Just (1,[])) [0] 0.001 10 5) &&
         isNothing (lbfgs (\_ -> Just (1,[2])) [1] 0.001 10 5)
        then printInt 1 else panic "limit"
