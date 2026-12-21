module RecordSelectorRt where

data Shape
  = Empty
  | Circle { radius :: Double }

main :: IO ()
main = printDouble (radius Empty)
