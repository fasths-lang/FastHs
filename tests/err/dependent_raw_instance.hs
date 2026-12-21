module Main where
import Data.Sized
import System.Time

data Local = Local
class Measure a where
  measure :: a -> Int
instance Measure Local where
  measure _ = primZeroVal ()

main :: IO ()
main = return ()
