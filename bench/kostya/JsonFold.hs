module Main where

import Data.Aeson (foldObjectArray)
import Signals
import System.FileView (readFileView)

type Row = (Int,Double,Double,Double)

-- Track the last occurrence of each coordinate, like Object / Map.
member :: Row -> Str -> Str -> Row
member row@(mask,x,y,z) key raw =
  if strLen key /= 1 then row
  else let c = strAt key 0
           ch = strAt raw 0
           numeric = ch == '-' || (ch >= '0' && ch <= '9')
           mark bit = if numeric then orI mask bit else andI mask (xorI bit (-1))
       in if c == 'x' then (mark 1,if numeric then fromDecimal raw else 0.0,y,z)
          else if c == 'y' then (mark 2,x,if numeric then fromDecimal raw else 0.0,z)
          else if c == 'z' then (mark 4,x,y,if numeric then fromDecimal raw else 0.0)
          else row

add :: Row -> Row -> Row
add (n,a,b,c) (mask,x,y,z) =
  if mask /= 7 then error "missing coordinate"
  else (n+1,a+x,b+y,c+z)

calc :: Str -> (Double,Double,Double)
calc s =
  let empty = (0,0.0,0.0,0.0)
  in case foldObjectArray "coordinates" empty member empty add s of
       Left msg -> error msg
       Right (n,x,y,z) ->
         if n == 0 then error "empty coordinates"
         else let d = fromIntegral n :: Double
              in (x/d,y/d,z/d)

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
