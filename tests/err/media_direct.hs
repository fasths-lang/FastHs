module Main where
raw :: Int -> Str -> Str -> Str -> Int
raw = _primitive "fast.mediaInto"
main :: IO ()
main = printInt (raw 1 "xx" "ab" "cd")
