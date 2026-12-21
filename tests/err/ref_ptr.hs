module Main where
import Foreign.Ptr
import Foreign.Marshal.Alloc
main :: IO ()
main = withRegion 512 $ do
  r <- newRef (nullPtr :: Ptr Int)
  withRegion 64 $ do
    p <- mallocBytes 8
    writeRef r p
  q <- readRef r
  printInt (ptrToAddr q)
