module Main where
import Control.Concurrent

data Box = Box (Ref Int)

main :: IO ()
main = withRegion 65536 $ do
  ref <- newRef 0
  let boxes = [Box ref]
  withChannel (\_ -> case head boxes of Box r -> readRef r >> return ()) (\_ -> return ())
