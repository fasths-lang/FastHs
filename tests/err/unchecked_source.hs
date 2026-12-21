module Main where
unsafeByte :: Str -> Int -> Int
unsafeByte = _primitive "fast.strAtKnown"
main :: IO ()
main = printInt (unsafeByte "x" 7)
