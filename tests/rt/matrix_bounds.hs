module Main where
import qualified Data.Matrix as M
main :: IO ()
main = withRegion 4096 $ do
  let a = M.generate 2 3 (\_ _ -> 1)
  print (M.at a 0 3)
