module Main where
import Control.Concurrent
import System.Region (remainingRegionBytes)

main :: IO ()
main = withRegion 65536 $
  withChannel (\_ -> remainingRegionBytes >> return ()) (\_ -> return ())
