module Main where
import Data.Sized
import System.Time

data Local = Local
class Measure a where
  measure :: a -> Int
instance Measure Local where
  measure _ = sizeInt 7

-- Import and type-check the complete clock module, but keep this
-- runtime-only fixture independent of the host clock ABI.
clock :: IO Int
clock = getMonotonicNs

main :: IO ()
main = withRegion 65536 (printInt (measure Local))
