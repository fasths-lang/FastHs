module Main where
import Data.Sized
import qualified Data.Vector as V
import qualified System.Time as Time

adjacent :: Vec 32768 Int -> Int
adjacent v = sumInt (slice 0 16384 v) + sumInt (slice 16384 16384 v)

windows :: Int -> V.Vector Int -> Int
windows rounds xs =
  let go i total =
        if i == rounds then total
        else case fromVector 32768 (V.slice i 32768 xs) of
          Nothing -> error "wrong window length"
          Just v -> go (i+1) (total + adjacent v)
  in go 0 0

main :: IO ()
main = withRegion 16777216 $ do
  rounds <- readInt
  let xs = V.generate (32768 + rounds) (\i -> rem i 97 - 48)
  t <- Time.getMonotonicNs
  let result = windows rounds xs
  end <- Time.getMonotonicNs
  printInt result
  printInt (end - t)
