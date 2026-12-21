module Main where

-- Two C aliases share exactly one ABI. The hidden World argument exists
-- only on the internal side of the effectful export.
inc :: Int -> Int
inc x = x + 1
foreign export ccall "hs_increment" inc :: Int -> Int
foreign import ccall "hs_increment" left :: Int -> Int
foreign import ccall "hs_increment" right :: Int -> Int

echo :: Int -> IO Int
echo x = return x
foreign export ccall "hs_echo" echo :: Int -> IO Int
foreign import ccall "hs_echo" callEcho :: Int -> IO Int

main :: IO ()
main = do
  y <- callEcho (left (right 40))
  printInt y
