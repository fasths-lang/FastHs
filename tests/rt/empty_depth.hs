module Main where
loop :: Int -> IO Int
loop 0 = withRegion 0 (return 7)
loop n = withRegion 0 (loop (n-1))
main :: IO ()
main = loop 256 >>= printInt
