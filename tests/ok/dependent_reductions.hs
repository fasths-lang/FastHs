module Main where
import Data.Sized
import qualified Data.Vector as V

run :: Vec 259 Int -> Int
run xs = sumInt (slice 1 257 xs) + sumInt (slice 5 7 xs)

adjacent :: Vec 259 Int -> Int
adjacent xs = sumInt (slice 1 128 xs) + sumInt (slice 129 129 xs)

main :: IO ()
main = withRegion 65536 $ do
  let v = tabulate 259 finInt
  printInt (run v)
  printInt (adjacent v)
  printInt (sumInt (slice 259 0 v))
  printInt (sumInt (tabulate 3 (\i -> maxBound)))
  case withSize (V.fromList (reverse (V.toList (forget v)))) of
    Pack n xs -> printInt (sumInt xs)
  case fromVector 259 (V.fromList (reverse (V.toList (forget v)))) of
    Just xs -> printInt (adjacent xs)
    Nothing -> printInt (-1)
