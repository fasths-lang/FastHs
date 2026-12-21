module Main where
raw :: Int -> Int -> Int -> Int -> Str -> Str
raw = _primitive "fast.schurF64"
main :: IO ()
main = printInt 1
