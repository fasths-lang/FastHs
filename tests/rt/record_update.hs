module RecordUpdateRt where

data Shape
  = Empty
  | Circle { radius :: Double }

main :: IO ()
main = do
  let s = Empty
  printDouble (radius (s { radius = 1.0 }))
