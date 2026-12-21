module Main where
import Data.Sized
import qualified Data.Vector as V

segments :: Vec 259 Int -> Int
segments xs = xorI (xorInt (slice 0 127 xs)) (xorInt (slice 127 132 xs))

mixed :: Vec 259 Int -> Int
mixed xs = orI (xorInt (slice 0 127 xs)) (xorInt (slice 127 132 xs))

bits :: Vec n Int -> IO ()
bits xs = do
  printInt (xorInt xs)
  printInt (orInt xs)
  printInt (andInt xs)

main :: IO ()
main = withRegion 262144 $ do
  let v = tabulate 259 (\i -> if finInt i == 127 then minBound else -3)
  printInt (segments v)
  printInt (mixed v)
  bits (slice 0 0 v)
  bits (slice 1 127 v)
  bits (slice 1 128 v)
  bits (slice 1 129 v)
  case fromVector 259 (V.fromList (reverse (V.toList (forget v)))) of
    Just rev -> bits rev
    Nothing -> printInt 777
