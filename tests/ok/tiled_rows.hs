module Main where
import qualified Data.Vector as V

row :: Int -> [Double] -> Int -> Int -> Int -> Double -> [Double] -> [Double]
row n b i p j scale c =
  if j == n then c
  else let d = i*n+j
           value = primPackedAt c d + scale * primPackedAt b (p*n+j)
       in row n b i p (j+1) scale (primListPoke c d value)

panel :: Int -> Int -> [Double] -> [Double] -> Int -> Int -> [Double] -> [Double]
panel k n b a i p c =
  if p == k then c
  else panel k n b a i (p+1) (row n b i p 0 (primPackedAt a (i*k+p)) c)

make :: Int -> (Int -> Double) -> [Double]
make m f = V.toList (V.generate m f)

trial :: Int -> Int -> Int -> Bool
trial k n first =
  let left j = fromIntegral (rem (5*j) 17 - 8) / 3.0
      right j = fromIntegral (rem (7*j) 23 - 11) / 11.0
      init j = fromIntegral (j-5) / 7.0
      a = make (k*2) left
      b = make (k*n) right
      c = make (3*n) init
      out = panel k n b a 1 first c
      expected j =
        if j < n || j >= n*2 then init j
        else foldl (\s t -> s + left (k+t) * right (t*n+j-n)) (init j) [first..k-1]
  in all (\j -> f64ToBits (primPackedAt out j) == f64ToBits (expected j)) [0..3*n-1]

main :: IO ()
main = withRegion 16777216 $ do
  print (all (\k -> all (\n -> trial k n 0 && trial k n (quot k 2))
              [1,3,4,5,7,8,11,16,17,33]) [0,1,3,4,5,6,7,8,9,13])
  let a = make 8 (\_ -> 1.0)
      b = make 16 (\_ -> 1.0)
      same = panel 4 4 b a 1 0 b
  print (take 4 (drop 4 same) == replicate 4 6.0)
  let source = make 16 (\j -> fromIntegral (j+1))
      dest = make 4 (\_ -> 0.0)
  print (panel 4 4 (reverse source) a 0 0 dest == [40.0,36.0,32.0,28.0])
  let scale = make 4 (\i -> if i == 0 then 1.0e20 else if i == 2 then -1.0e20 else 1.0)
      ones = make 20 (\_ -> 1.0)
      zeros = make 5 (\_ -> 0.0)
  print (panel 4 5 ones scale 0 0 zeros == replicate 5 1.0)
