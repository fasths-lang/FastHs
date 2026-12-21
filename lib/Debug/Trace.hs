module Debug.Trace
  ( trace
  , traceShow
  , traceShowId
  ) where

trace :: String -> a -> a
trace _ x = x

traceShow :: Show a => a -> b -> b
traceShow _ y = y

traceShowId :: Show a => a -> a
traceShowId x = x
