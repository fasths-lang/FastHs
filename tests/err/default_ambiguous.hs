module DefaultAmbiguousErr where

default ()

main :: IO ()
main = withRegion 65536 (print (1 + 2))
