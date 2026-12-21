module Main where
import Control.Concurrent

main :: IO ()
main = withRegion 65536 $
  withChannel (\_ -> withRegion 64 (return ())) (\_ -> return ())
