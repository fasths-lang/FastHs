module Main where
import Data.Sized
import qualified Data.Vector as V
import qualified System.Time as Time

pair :: V.Vector Int -> V.Vector Int -> Int
pair x y = case (withSize x, withSize y) of
  (Pack n a, Pack m b) ->
    if eqSize n m then dot a b else error "bad shape"

total :: Int -> Int -> V.Vector Int -> V.Vector Int -> Int
total width rounds a b =
  let go i acc =
        if i == rounds then acc
        else go (i+1) (acc + pair (V.slice i width a) (V.slice (rounds-i) width b))
  in go 0 0

main :: IO ()
main = withRegion 16777216 $ do
  width <- readInt
  rounds <- readInt
  let a = V.generate (width + rounds) (\i -> rem i 97)
      b = V.generate (width + rounds) (\i -> rem i 113)
  t <- Time.getMonotonicNs
  let result = total width rounds a b
  t2 <- Time.getMonotonicNs
  printInt result
  printInt (t2 - t)
