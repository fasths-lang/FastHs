module RegionCap where

main :: IO ()
main = withRegion 64 $ do
  let xs = [1..100]
  printInt (sum xs)
