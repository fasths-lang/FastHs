module Main where
f :: Int -> Int
f x = x
foreign export stdcall "foo" f :: Int -> Int
main :: IO ()
main :: IO ()
main = return ()
