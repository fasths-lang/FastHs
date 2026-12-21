module Main where
f :: Int -> Bool
f x = x > 0
foreign export ccall "qa_wrong" f :: Int -> Int
main :: IO ()
main = return ()
