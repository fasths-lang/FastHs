module Main where

import qualified Data.Matrix as M
import qualified Data.Aeson as J
import qualified Data.Base64 as B
import Data.Word

check :: Bool -> IO ()
check x = if x then printInt 1 else panic "SIMD mismatch"

reject :: Either a b -> Bool
reject (Left _) = True
reject _ = False

matrix :: Int -> Int -> Int -> Bool
matrix m k n =
  let a = M.generate m k (\i t -> fromIntegral (rem (7*i+11*t) 29-14) / 7.0)
      b = M.generate k n (\t j -> fromIntegral (rem (17*t+5*j) 31-15) / 3.0)
      strict = M.multiply a b
      native = M.multiplyNative a b
      fast = M.multiplyFast a b
      dot i j t z = if t == k then z
                    else dot i j (t+1) (z + M.at a i t * M.at b t j)
      go i j = if i >= m then True
               else if j >= n then go (i+1) 0
               else let ref = dot i j 0 0.0
                    in f64ToBits (M.at strict i j) == f64ToBits ref &&
                       abs (M.at fast i j - ref) < 1.0e-9 && abs (M.at native i j - ref) < 1.0e-9 && go i (j+1)
  in M.rows strict == m && M.columns native == n && go 0 0

codec :: Int -> Bool
codec n =
  let bytes = map (\i -> fromIntegral (rem (i*193+13) 256) :: Word8) [0..n-1]
      build i buf = if i == n then buf else build (i+1) (primStrPoke buf (i+1) (chr (rem (i*193+13) 256)))
      input = strSlice (build 0 (primStrAlloc (n+2))) 1 n
      encoded = B.encodeBase64Bytes input
  in strToChars encoded == B.encodeBase64 bytes && B.decodeBase64Bytes encoded == Right input

main :: IO ()
main = withRegion (32*1024*1024) $ do
  check (all codec ([0..96] ++ [127,128,129,255,256,257,1024]))
  let msg = B.encodeBase64Bytes (strConcat (replicate 73 "abc"))
      bad i = reject (B.decodeBase64Bytes (strConcat [strSlice msg 0 i,"!",strSlice msg (i+1) (strLen msg-i-1)]))
  check (all bad [0..strLen msg-1])
  check (B.decodeBase64Bytes (strConcat [strSlice msg 0 31,"\r\n",strSlice msg 31 (strLen msg-31)]) ==
         Right (strConcat (replicate 73 "abc")))
  check (matrix 0 5 4 && matrix 3 0 9 && matrix 7 3 0 && matrix 2 2 2)
  check (matrix 4 1 12 && matrix 5 17 13 && matrix 9 301 27 && matrix 8 600 12)
  let sums = J.sumObjectColumns "rows" ["v","u"]
  check (sums "{\"rows\":[{\"u\":2,\"v\":5,\"s\":\"A\"},{\"u\":-1,\"v\":1.5,\"s\":\"different\"}]}" ==
         Right (2,[6.5,1.0]))
  check (sums "{\"rows\":[{\"u\":2,\"v\":5},{\"v\":4,\"u\":null,\"\\u0075\":1}]}" ==
         Right (2,[9.0,3.0]))
  check (sums "{\"rows\":[]}" == Right (0,[0.0,0.0]) &&
         reject (sums "{\"rows\":[{\"u\":1}]}") &&
         reject (sums "{\"rows\":[{\"v\":0,\"u\":true}]}"))
  check (reject (sums "{\"rows\":[{\"u\":1,\"v\":2},{\"u\":01,\"v\":2}]}") &&
         reject (sums "{\"rows\":[{\"u\":1,\"v\":2}],\"rows\":[]}") &&
         reject (sums "{\"rows\":[{\"u\":1,\"v\":2},]}"))
