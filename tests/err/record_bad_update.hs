module RecordBadUpdateErr where

data Shape
  = Circle { radius :: Double }
  | Rect   { width :: Double }

main :: IO ()
main = do
  let c = Circle { radius = 1.0 }
      _ = c { radius = 2.0, width = 3.0 }
  printInt 0
