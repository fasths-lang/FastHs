module PackedBounds where

main :: IO ()
main = withRegion 4096 (printInt (primPackedAt (reverse (tail [1..3])) 2))
