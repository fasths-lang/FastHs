module Main where
import qualified Data.Media.Buffer as B

main :: Effect [State,Console] ()
main = B.withBuffer 512 8 (B.writeTo 1)
