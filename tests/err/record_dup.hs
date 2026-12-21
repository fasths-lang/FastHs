module RecordDupErr where

data Point = Point { px :: Int, py :: Int }

main :: IO ()
main = printInt (px (Point { px = 1, px = 2 }))
