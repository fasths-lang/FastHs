module Main where
import Data.Sized

both :: Vec n Int -> Vec m Int -> (Vec n Int, Vec (m+m) Int)
both xs ys =
  let loop flag a b spare = case flag of
        Just i -> loop Nothing a b (append spare spare)
        Nothing -> (a, append b b)
  in loop (Just 1) xs ys ys

carry :: Vec n Int -> Vec m Int -> Maybe (Vec n Int)
carry xs ys =
  let loop i a b = if i == 0 then a else loop (i-1) a (append b b)
  in loop 2 (Just xs) ys

swap :: Vec n Int -> Vec m Int -> (Vec m Int, Vec (n+n) Int)
swap xs ys =
  let walk i pair extra = case pair of
        (a,b) -> if i == 0 then (b, append a a) else walk (i-1) pair (append extra extra)
  in walk 2 (xs,ys) xs

main :: IO ()
main = withRegion 65536 $ do
  let x = tabulate 3 finInt
      y = tabulate 4 finInt
      (a,b) = both x y
      (c,d) = swap x y
  printInt (sumInt a + sumInt b)
  printInt (sumInt c + sumInt d)
  case carry x y of
    Nothing -> printInt 0
    Just v -> printInt (sumInt v)
