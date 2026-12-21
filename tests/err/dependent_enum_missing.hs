module Main where
index data Phase = Cold | Hot
bad :: Phase -> Int
bad Cold = 2

main :: IO ()
main = return ()
