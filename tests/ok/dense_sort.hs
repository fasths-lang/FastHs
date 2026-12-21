module Main where
import qualified Data.List as L
import qualified Data.Vector as V

trial :: Int -> Int -> Bool
trial base n =
  let key i = base + rem (i*73) 149
      xs = reverse (V.toList (V.generate n key))
      ys = L.sort xs
  in ys == L.sortBy compare xs && xs == reverse (map key [0..n-1])

main :: IO ()
main = withRegion 4194304 $ do
  print (all (\n -> trial (-100) n) [0,1,255,256,257,4097])
  print (trial minBound 513 && trial (maxBound-148) 513)
  let extremes = V.toList (V.generate 511 (\i -> if even i then minBound else maxBound)) :: [Int]
  print (L.sort extremes == replicate 256 minBound ++ replicate 255 maxBound)
  let constant = replicate 512 (-17 :: Int)
  print (L.sort constant == constant && L.sort "FastHs" == "FHasst")
