module Main where
import Foreign.Ptr
import Foreign.Marshal.Alloc
main :: IO ()
main = do
  p <- IO (primWithRegion 64 (unIO (mallocBytes 8 :: IO (Ptr Int))))
  printInt (ptrToAddr p)
