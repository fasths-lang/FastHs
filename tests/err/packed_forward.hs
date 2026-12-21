module Main where
raw :: [Int] -> Int -> Int
raw = _primitive "fast.packedAtForward"
main :: IO ()
main = withRegion 128 (printInt (raw [1..2] 0))
