module Main where

import Data.Aeson (sumObjectColumns)
import Signals
import System.FileView (readFileView)

calc :: Str -> (Double,Double,Double)
calc s =
  case sumObjectColumns "coordinates" ["x","y","z"] s of
    Left msg -> error msg
    Right (n,[x,y,z]) ->
      if n == 0 then error "empty coordinates"
      else let d = fromIntegral n :: Double in (x/d,y/d,z/d)
    _ -> error "bad column count"

main :: IO ()
main = withRegion (768 * 1024 * 1024) $ do
  if calc "{\"coordinates\":[{\"y\":0.5,\"z\":0.25,\"x\":2.0}]}" /= (2.0,0.5,0.25)
    then panic "JSON self-test" else do
    args <- getArgs
    let path = case args of
                 [s] -> s
                 _ -> "/tmp/1.json"
    -- The runner pins an immutable regular file for the whole run.
    -- Page faults for borrowed pages are inside the measured interval.
    file <- readFileView path
    case file of
      Nothing -> panic "could not open JSON input"
      Just s -> do
        start
        case calc s of
          (x,y,z) -> do
            stop
            putStrLn (strConcat [showDouble x, " ", showDouble y, " ", showDouble z])
