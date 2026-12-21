module Main where
import Data.Maybe (fromJust)
import Graphics.Statistics
import qualified Statistics.Distribution as D
import qualified Statistics.Sample as S
import Statistics.Inference (tTest,Alternative(..))
import Crypto.Random (mkStdGen)

save :: Str -> Str -> Str -> Str -> [Layer] -> IO ()
save path title x y layers = writeFile path (fromJust (svg 840 480 title x y layers))

main :: IO ()
main = withRegion 268435456 $ do
  let law = D.Normal 0 1
      (xs,seed) = fromJust (D.draws law 256 (mkStdGen 42))
      (noise,_) = fromJust (D.draws (D.Normal 0 0.8) 256 seed)
      ys = zipWith (\x e -> 1.5*x+0.4+e) xs noise
      grid = map (\i -> fromIntegral i/20) [-80..80]
      pdf = fromJust (D.densities law grid)
      cdf = fromJust (D.probabilities law grid)
  print (fromJust (S.summary xs))
  print (fromJust (tTest TwoSided 0.95 0 xs))
  save "histogram.svg" "Normal sample & density estimates" "Value" "Density"
    [fromJust (hist "Sample" True 24 (-4) 4 xs),fromJust (density "Gaussian KDE" 0.32 xs grid),
     Lines "Normal (0, 1)" (zip grid pdf)]
  save "ecdf.svg" "Cumulative probability" "Value" "Probability"
    [fromJust (ecdf "Empirical" xs),Lines "Theoretical" (zip grid cdf)]
  save "fit.svg" "Linear regression" "Predictor" "Response"
    [Points "Observations" (zip xs ys),fromJust (regression "Least squares" xs ys)]
  save "qq.svg" "Normal Q-Q plot" "Theoretical quantiles" "Sample quantiles"
    [fromJust (qqnorm "Sample" xs),Lines "Identity" [(-3,-3),(3,3)]]
  save "boxplot.svg" "Spread and outliers" "Group" "Value"
    [fromJust (boxplot "Predictor" 1 xs),fromJust (boxplot "Response" 2 ys)]
