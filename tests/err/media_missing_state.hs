module Main where
import qualified Data.Media.Buffer as B

main :: Effect [Console] ()
main = B.withBuffer 512 8 (\b -> B.readByte b 0 >>= printInt)
