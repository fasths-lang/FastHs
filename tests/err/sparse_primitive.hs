module Main where
raw :: Int -> Int -> Int -> Int -> [Int] -> [Int] -> [Double] -> [Double] -> [Double]
raw = _primitive "fast.sparseF64"
main :: IO ()
main = printInt 1
