module Main where
import Control.Concurrent

main :: IO ()
main = withRegion 65536 $ do
  n <- withChannel (\_ -> printInt 1) (\_ -> return 0)
  printInt n
