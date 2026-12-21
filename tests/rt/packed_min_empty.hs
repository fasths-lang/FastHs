module Main where
main :: IO ()
main = withRegion 4096 $ printInt (minimum ([] :: [Int]))
