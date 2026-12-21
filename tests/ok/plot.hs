module Main where
import Graphics.Plot
import Graphics.Image
import Graphics.ThreeD (Vec3(..))
import qualified Data.Matrix as M
import Data.Maybe (isNothing)

main :: IO ()
main = withRegion 8388608 $ do
  let ps = [(-1,-1),(1,1)]
      traces = [Curve 4 ps,Scatter 9 1 ps]
      view = View (-1) 1 (-1) 1
  case plot 21 11 view traces of
    Just im -> if pixel im 10 5 == 4 && pixel im 0 10 == 9 && pixel im 20 0 == 9
               then printInt 1 else panic "plot sample"
    _ -> panic "plot"
  let a = M.generate 2 3 (\i j -> fromIntegral (i+j))
  case heatmap a 0 3 of
    Just im -> if pixel im 2 1 == palette 1 then printInt 1 else panic "heatmap"
    _ -> panic "unexpected failure"
  if isNothing (plot 3 5 (View 1 1 0 1) []) && isNothing (heatmap a 0 0) &&
     length (surface 5 4 (\_ _ -> V 0 0 1) (\_ _ -> 0)) == 24
    then printInt 1 else panic "extent"
