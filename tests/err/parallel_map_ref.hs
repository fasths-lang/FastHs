module Main where
import Control.Concurrent
main :: IO ()
main = withRegion 65536 $ do
  r <- newRef 4
  printInt (sum (parMap 2 (\_ -> 1) [r]))
