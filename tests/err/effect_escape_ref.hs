module Main where
import Control.Concurrent

data Box = Box (Ref Int)

main :: IO ()
main = withRegion 65536 $ do
  ref <- newRef 0
  let boxes = [Box ref]
      f i = case head boxes of Box r -> unIO (readRef r) World + i
  printInt (sum (parGenerate 4 8 f))
