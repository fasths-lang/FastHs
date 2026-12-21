module Main where

-- Verify strict trap preservation inside fused let-bound list pipelines:
-- even though length ignores element values, strict Haskell 2010 semantics
-- must evaluate map's function on every element and trigger divide by zero.
main :: IO ()
main = withRegion (4 * 1024 * 1024) $ do
  let xs = [1..10]
      ys = map (\x -> quot 100 (x - 5)) xs
  printInt (length ys)
