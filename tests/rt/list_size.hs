module ListSize where

main :: IO ()
main = withRegion 4096 (printInt (sum (primListSnoc maxBound [] 1)))
