module Main where
import qualified System.Time as Time

ascending :: Int -> Int -> Int -> Int -> Int
ascending rows cols salt seed =
  let outer i s =
        if i >= rows then s
        else let inner j a =
                   if j >= cols then a
                   else inner (j+1) (a + xorI (i*salt) (j+7))
             in outer (i+1) (inner 0 s)
  in outer 0 seed

descending :: Int -> Int -> Int -> Int -> Int
descending rows cols salt seed =
  let outer i s =
        if i <= 0 then s
        else let inner j a =
                   if j <= 0 then a
                   else inner (j-1) (xorI (orI (i*j+salt) (i+j*3) + j) a)
             in outer (i-1) (inner cols s)
  in outer rows seed

main :: IO ()
main = withRegion 65536 $ do
  mode <- readInt
  rows <- readInt
  cols <- readInt
  salt <- readInt
  seed <- readInt
  start <- Time.getMonotonicNs
  let result = if mode == 0 then ascending rows cols salt seed else descending rows cols salt seed
  end <- Time.getMonotonicNs
  printInt result
  printInt (end - start)
