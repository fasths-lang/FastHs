module ListCompRegionErr where

main :: IO ()
main = printInt (length [ x * 2 | x <- [1..5] ])
