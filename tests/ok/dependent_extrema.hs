module Main where
import Data.Sized
import qualified Data.Vector as V

main :: IO ()
main = withRegion 262144 $ do
  let v = tabulate 259 (\i -> if finInt i == 131 then minBound else if finInt i == 237 then maxBound else finInt i - 99)
      one = tabulate 1 (\_ -> -7)
  printInt (minimumInt one)
  printInt (maximumInt one)
  printInt (maximumInt (slice 0 127 v))
  printInt (minimumInt (slice 0 128 v))
  printInt (minimumInt v)
  printInt (maximumInt v)
  case fromVector 259 (V.fromList (reverse (V.toList (forget v)))) of
    Just xs -> do
      printInt (minimumInt xs)
      printInt (maximumInt xs)
    Nothing -> printInt 0
