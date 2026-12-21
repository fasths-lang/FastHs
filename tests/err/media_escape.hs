module Main where
import qualified Data.Media.Buffer as B

main :: IO ()
main = withRegion 1024 $ do
  v <- B.withBuffer 256 4 return
  B.readByte v 0 >>= printInt
