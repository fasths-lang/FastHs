module Main where
raw :: Int -> Int -> Int -> Int -> Str -> Str
raw = _primitive "fast.jacobiF64"
main :: IO ()
main = withRegion 4096 (printInt (strLen (raw 1 1 1 1 "abc")))
