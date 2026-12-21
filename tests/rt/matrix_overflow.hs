module Main where
import qualified Data.Matrix as M
main :: IO ()
main = withRegion 4096 $ do
  let a = M.generate maxBound 0 (\_ _ -> 1)
      b = M.generate 0 2 (\_ _ -> 2)
  print (M.at (M.multiplyNative a b) 0 0)
