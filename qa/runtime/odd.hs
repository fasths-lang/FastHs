module Odd where

-- The rounded 8-byte bump cannot fit. The C fallback must still accept
-- a three-byte allocation in a three-byte region, counting it exactly once.
main :: IO ()
main = withRegion 3 $ do
  p <- IO (primAllocaBytes 3)
  IO (primPokeI8 (p + 2) 77)
  x <- IO (primPeekU8 (p + 2))
  printInt x
