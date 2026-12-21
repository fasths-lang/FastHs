module Main where
foreign import stdcall "foo" foo :: Int -> Int
main :: IO ()
main = printInt (foo 1)
