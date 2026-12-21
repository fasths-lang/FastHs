module Main where
import Data.Sized

-- Keep the two input lengths independent until they have been compared.
numbers :: Size -> (some (n :: Size) | Vec n Int)
numbers n = Pack n (tabulate n (\i -> finInt i + 1))

compareVectors :: (some (n :: Size) | Vec n Int)
               -> (some (m :: Size) | Vec m Int)
               -> Effect [Console] ()
compareVectors (Pack n xs) (Pack m ys) =
  if eqSize n m
  then printInt (dot xs ys)
  else putStrLn "different lengths"

main :: Effect [Console] ()
main = withRegion 1048576 $ do
  a <- readInt
  b <- readInt
  -- A valid Size can still be too large for this example's region.
  case (toSize a, toSize b) of
    (Just n, Just m) ->
      if a <= 4096 && b <= 4096
      then compareVectors (numbers n) (numbers m)
      else putStrLn "too large"
    _ -> putStrLn "negative length"
