module Main where
import qualified System.Time as Time

data Group = First | Second | Other

groupOf :: Int -> Group
groupOf x = case andI x 3 of
  0 -> First
  1 -> Second
  _ -> Other

-- Both paths address a different part of the same alphabet. The two
-- reads use an if join and a switch join with a default arm.
letters :: Int -> Group -> Int
letters x g =
  let a = if andI x 16 == 0 then andI x 7 else 8 + andI x 7
      b = case g of
        First -> andI x 1
        Second -> 2 + andI x 1
        _ -> 4 + andI x 3
  in ord (strAt "0123456789abcdef" a) + ord (strAt "abcdefgh" b)

total :: Int -> Int -> Int
total seed count =
  let go i acc =
        if i >= count then acc
        else go (i+1) (acc + letters (seed + i) (groupOf (seed + i)))
  in go 0 0

main :: IO ()
main = withRegion 65536 $ do
  seed <- readInt
  count <- readInt
  t <- Time.getMonotonicNs
  let result = total seed count
  end <- Time.getMonotonicNs
  printInt result
  printInt (end - t)
