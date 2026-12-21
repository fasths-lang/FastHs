module Main where
foreign import ccall "collide" asInt :: Int -> IO Int
foreign import ccall "collide" asDouble :: Double -> IO Int
main :: IO ()
main = do
  x <- asInt 7
  y <- asDouble 1.5
  printInt (x + y)
