module Main where
import Data.Sized
import qualified Data.Vector as V

left :: Vec 259 Int -> Int
left xs = sumInt (slice 1 127 xs) + sumInt (slice 128 128 xs) + sumInt (slice 256 2 xs)
right :: Vec 259 Int -> Int
right xs = sumInt (slice 0 128 xs) + (sumInt (slice 128 128 xs) + sumInt (slice 256 3 xs))

prefix :: foreach (k :: Size) -> foreach (m :: Size) -> (k+m <= n) => Vec n Int -> Int
prefix k m xs = sumInt (slice 0 k xs) + sumInt (slice k m xs)

separate :: foreach (k :: Size) -> foreach (m :: Size) -> (k+m <= n) => Vec n Int -> Int
separate k m xs = sumInt (slice 0 k xs) + sumInt (slice m k xs)

main :: IO ()
main = withRegion 262144 $ do
  let v = tabulate 259 finInt
  printInt (left v)
  printInt (right v)
  printInt (prefix 127 128 v)
  printInt (prefix 0 0 v)
  printInt (prefix 259 0 v)
  printInt (separate 3 5 v)
  printInt (separate 3 2 v)
  printInt (separate 2 4 v)
  case fromVector 259 (V.fromList (reverse (V.toList (forget v)))) of
    Just xs -> do
      printInt (left xs)
      printInt (prefix 127 128 xs)
    Nothing -> printInt (-1)
