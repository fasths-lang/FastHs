module ListRegion where

main :: IO ()
main = withRegion 4096 $ do
  let outer = snoc (snoc (snoc [] 1) 2) 3
  withRegion 0 (printInt (length (snoc outer 4)))
