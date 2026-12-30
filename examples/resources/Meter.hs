module Meter where

step :: Int -> Int -> Int
step state event = state * 33 + event

foreign export ccall "meter_step" step :: Int -> Int -> Int

-- The inner region can use the remaining bytes after the first Int.
record :: Int -> Effect [State] ()
record event = withRegion 32 $ do
  state <- newRef 0
  withRegion 24 $ do
    sample <- newRef event
    n <- readRef sample
    old <- readRef state
    writeRef state (step old n)

main :: Effect [State] ()
main = record 42
