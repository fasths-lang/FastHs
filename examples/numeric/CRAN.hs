-- Install ggplot2, matrixStats and RColorBrewer using tools/cran/cran.py.
-- Fit a native Poisson GLM and send the fitted curve to a ggplot2 device.
module Main where

import qualified Data.Aeson as A
import qualified Statistics.GLM as G
import Statistics.CRAN
import Data.Maybe (fromJust)

expect :: Either String a -> IO a
expect (Right x) = return x
expect (Left msg) = panic (strFromChars msg)

numbers :: [Double] -> A.Value
numbers xs = A.Array (map A.Number xs)

layer :: Handle -> Handle -> IO Handle
layer p item = keep "base" "+" [Ref "" p,Ref "" item] >>= expect

main :: IO ()
main = withRegion 67108864 $ do
  let x = [1,2,3,4,5,6,7,8,9,10]
      y = [1,3,2,5,3,6,7,8,12,13]
      model = fromJust (G.glm G.Poisson (map (\v -> [v]) x) y)
      mu = G.fitted model
  if not (G.converged model) then panic "model did not converge" else return ()
  m <- call "matrixStats" "weightedMedian" [Value "x" (numbers y),Value "w" (numbers x)] >>= expect
  print m
  colors <- call "RColorBrewer" "brewer.pal" [Value "n" (A.Number 3),Value "name" (A.String "Dark2")] >>= expect
  let (blue,orange) = case colors of
        A.Array [a,b,_] -> (a,b)
        _ -> panic "invalid palette"
      xy zs = [Value "x" (numbers x),Value "y" (numbers zs)]
  frame <- keep "base" "data.frame" (xy y) >>= expect
  observed <- keep "ggplot2" "aes" (xy y) >>= expect
  fitted <- keep "ggplot2" "aes" (xy mu) >>= expect
  plot <- keep "ggplot2" "ggplot" [Ref "data" frame,Ref "mapping" observed] >>= expect
  points <- keep "ggplot2" "geom_point" [Value "colour" blue,Value "size" (A.Number 3)] >>= expect
  curve <- keep "ggplot2" "geom_line" [Ref "mapping" fitted,Value "colour" orange,Value "linewidth" (A.Number 1)] >>= expect
  labels <- keep "ggplot2" "labs" [Value "title" (A.String "Poisson regression"),
                                   Value "x" (A.String "Time"),Value "y" (A.String "Count")] >>= expect
  theme <- keep "ggplot2" "theme_minimal" [Value "base_size" (A.Number 14)] >>= expect
  final <- layer plot points >>= (\p -> layer p curve) >>= (\p -> layer p labels) >>= (\p -> layer p theme)
  _ <- call "grDevices" "svg" [Value "filename" (A.String "poisson.svg"),Value "height" (A.Number 4.5)] >>= expect
  _ <- keep "base" "print" [Ref "" final] >>= expect
  _ <- call "grDevices" "dev.off" [] >>= expect
  _ <- release final >>= expect
  putStrLn "poisson.svg"
