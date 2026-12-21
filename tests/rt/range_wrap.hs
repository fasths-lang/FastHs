module Main where
readAt :: Int -> Int
readAt n = ord (strAt "abcd" (maxBound + n))
main :: IO ()
main = printInt (readAt 1)
