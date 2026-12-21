module RecordUnknownErr where

data Point = Point { px :: Int, py :: Int }
data Other = Other { oz :: Int }

main :: IO ()
main = printInt (px (Point { px = 1, oz = 2 }))
