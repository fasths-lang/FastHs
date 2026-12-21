module Main where
import Foreign.Ptr
import Foreign.Marshal.Alloc
main :: IO ()
main = do
  p <- withRegion 64 (mallocBytes 8 :: IO (Ptr Int))
  printInt (ptrToAddr p)
