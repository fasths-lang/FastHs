module Main where
import Data.Sized
import qualified Data.Vector as V
import qualified System.Time as Time

-- The reductions are interleaved and the right pair appears in reverse
-- order. Only leaves from the same vector and operation may be joined.
interleaved :: Vec 32768 Int -> Vec 32768 Int -> Int
interleaved x y =
  let a = xorInt (slice 0 16383 x)
      b = sumInt (slice 0 8193 y)
      c = xorInt (slice 16383 16385 x)
      d = sumInt (slice 8193 24575 y)
  in xorI a c + (d + b)

windows :: Int -> V.Vector Int -> V.Vector Int -> Int
windows rounds xs ys =
  let go i total =
        if i == rounds then total
        else case fromVector 32768 (V.slice i 32768 xs) of
          Nothing -> error "wrong left window"
          Just x -> case fromVector 32768 (V.slice (rounds-i) 32768 ys) of
            Nothing -> error "wrong right window"
            Just y -> go (i+1) (total + interleaved x y)
  in go 0 0

main :: IO ()
main = withRegion 16777216 $ do
  rounds <- readInt
  let xs = V.generate (32768 + rounds) (\i -> rem (i*7879) 65537 - 32768)
      ys = V.generate (32768 + rounds) (\i -> rem i 97 - 48)
  t <- Time.getMonotonicNs
  let result = windows rounds xs ys
  end <- Time.getMonotonicNs
  printInt result
  printInt (end - t)
