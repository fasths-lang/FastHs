module Main where
main :: IO ()
main = withRegion 128 $ putStrLn (primStrCopy "abc" 0 "Z")
