module Main where
import Numeric.Boundary
import Numeric.Interpolation
import Numeric.ODE
import Data.Maybe (isNothing)
import qualified Data.Matrix as M

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "differential check"

main :: IO ()
main = withRegion 33554432 $ do
  check (poisson (\_ -> 2) 1 0 0 == Just [0,0.25,0] &&
         fmap (\xs -> sum (map abs (zipWith (-) xs [0,1,2,3,4])) < 1.0e-14) (poisson (\_ -> 0) 3 0 4) == Just True &&
         heatStep 1 1 1 [0,3,0] == Just [0,1,0] && isNothing (heatStep 1 0 0 [0,0,0]))
  check (isNothing (tridiagonal [1] [0,1] [1] [1,1]) &&
         isNothing (spline [] []) && isNothing (heatStep 1 1 1 []) &&
         isNothing (spline [1,1] [1,2]) && isNothing (pchip [1,2] [3]))
  check (case spline [0,1,2] [0,1,0] of
           Nothing -> False
           Just s -> evaluate s 0.5 == Just 0.6875 && slope s 1 == Just 0 &&
                     slope s 0 == Just 1.5 && isNothing (evaluate s 3))
  check (case pchip [0,1,3,6] [0,1,1,7] of
           Just s -> evaluate s 2 == Just 1 && slope s 1 == Just 0 && evaluate s 6 == Just 7
           _ -> False)
  check (bilinear (M.generate 2 3 (\i j -> fromIntegral (2*i+j))) 0.5 0.25 == Just 1)
  let f _ y = [last y,negate (head y)]
      run a b = rk45 f a b [0,1] 1.0e-11 1.0e-10 200
  check (case run 0 (pi/2) of
           Just [x,y] -> abs (x-1)+abs y < 1.0e-9
           _ -> False)
  check (case run (pi/2) 0 of
           Just [x,y] -> abs (x+1)+abs y < 1.0e-9
           _ -> False)
  check (isNothing (rk45 f 0 100 [1,0] 1.0e-12 0 1) &&
         isNothing (rk45 (\_ _ -> []) 0 1 [1] 0.001 0 5))
  -- A long adaptive solve must not retain all seven stage continuations.
  check (case rk45 f 0 8 [0,1] 1.0e-11 1.0e-11 600 of
           Just [x,y] -> abs (x-sin 8)+abs (y-cos 8) < 2.0e-10
           _ -> False)
