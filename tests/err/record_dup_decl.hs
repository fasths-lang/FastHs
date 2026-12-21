module RecordDupDeclErr where

data Point = Point { px :: Int, px :: Int }

main :: IO ()
main = printInt 0
