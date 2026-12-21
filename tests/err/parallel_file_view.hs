module Main where

import Control.Concurrent
import System.FileView

main :: IO ()
main = withRegion 65536 $
  withChannel (\_ -> readFileView "file" >> return ()) (\_ -> return ())
