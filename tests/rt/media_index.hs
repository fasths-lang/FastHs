module Main where
import qualified Data.Media.Buffer as B

main :: IO ()
main = B.withBuffer 512 4 (\b -> B.readByte b 4 >>= printInt)
