module Main where
raw :: Int -> Str -> Str
raw = _primitive "fast.base64"
main :: IO ()
main = withRegion 4096 (printInt (strLen (raw 0 "abc")))
