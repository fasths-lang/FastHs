module Main where
main :: IO ()
main = withRegion 128 $ putStrLn (primStrPoke "abc" 0 'z')
