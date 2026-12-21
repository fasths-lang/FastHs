module Main where
import qualified Data.Vector as V

row :: Int -> [Double] -> Int -> Int -> Int -> Double -> [Double] -> [Double]
row n b i p j x c =
  if j == n then c
  else let dst = i*n+j
           v = primPackedAt c dst + x * primPackedAt b (p*n+j)
       in row n b i p (j+1) x (primListPoke c dst v)

panel :: Int -> Int -> [Double] -> [Double] -> Int -> Int -> [Double] -> [Double]
panel k n b a i p c =
  if p == k then c
  else panel k n b a i (p+1) (row n b i p 0 (primPackedAt a (i*k+p)) c)

rows :: Int -> Int -> Int -> [Double] -> [Double] -> Int -> [Double] -> [Double]
rows m k n b a i c =
  if i == m then c else rows m k n b a (i+1) (panel k n b a i 0 c)

make :: Int -> (Int -> Double) -> [Double]
make n f = V.toList (V.generate n f)

trial :: Int -> Int -> Int -> Bool
trial k n first =
  let m = 4
      x i = fromIntegral (rem (i*17) 23-7) / 7.0
      y i = fromIntegral (rem (i*23) 37-17) / 11.0
      z i = fromIntegral (2*i-17) / 5.0
      out = rows m k n (make (n*k) y) (make (m*k) x) first (make (n*m) z)
      check h =
        let i = quot h n
            j = rem h n
            ref = if i < first then z h
                  else foldl (\v p -> v + x (i*k+p) * y (p*n+j)) (z h) [0..k-1]
        in f64ToBits (primPackedAt out h) == f64ToBits ref
  in all check [0..m*n-1]

main :: IO ()
main = withRegion 16777216 $ do
  print (all (\k -> all (\n -> trial k n 0 && trial k n 2) [3,4,5,17])
         [1,4,7,8,60,64,65,68,132])
  let one _ = 1.0 :: Double
      b = make 16 one
      aliased = rows 2 4 4 b (make 8 one) 0 b
  print (take 8 aliased == replicate 4 5.0 ++ replicate 4 14.0)
  let a = make 136 (\i -> if rem i 68 == 63 then 1.0e20 else if rem i 68 == 64 then -1.0e20 else 1.0)
      c = rows 2 68 5 (make 340 one) a 0 (make 10 one)
  print (c == replicate 10 3.0)
