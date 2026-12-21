module Main where
raw :: Int -> Str -> Str -> Str
raw = _primitive "fast.mediaKernel"
main :: IO ()
main = withRegion 4096 (printInt (strLen (raw 1 "abc" "xyz")))
