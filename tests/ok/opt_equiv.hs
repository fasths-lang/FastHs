module Main where

import Data.Int
import Data.Word

-- Differential -O0 vs -O2 equivalence checks for all compiler optimizations:
-- linear let-list fusion, reverse/foldl/foldr/mapFilter/filterMap/range fusion,
-- IEEE-754 non-associativity preservation, small MData SLoop TCO & return-by-value,
-- direct primitive Int/Char/Str/Word/Int8..64 ops, short/dynamic strEq & UTF-8 fast paths.

data Acc3 = Acc3 Int Int Int deriving (Eq, Show)

data SmallPair = SmallPair Int Int deriving (Eq, Show)

tcoAcc :: Int -> Acc3 -> Acc3
tcoAcc 0 acc = acc
tcoAcc n (Acc3 a b c) =
  tcoAcc (n - 1) (Acc3 (a + n) (b `xorI` n) (if rem n 2 == 0 then c + 1 else c))

retSmallPair :: Int -> SmallPair
retSmallPair x = SmallPair (x * 3 + 1) (x - 7)

retMaybe :: Int -> Maybe Int
retMaybe x = if x > 0 then Just (x * 2) else Nothing

retEither :: Int -> Either Int Int
retEither x = if rem x 2 == 0 then Right (quot x 2) else Left (x * 3 + 1)

-- Opaque barrier: uses list twice so fusion cannot eliminate it.
materialize :: [a] -> [a]
materialize xs = if length xs >= 0 then xs else []

main :: IO ()
main = withRegion (32 * 1024 * 1024) $ do
  -- 1. Non-commutative foldl / foldr + reverse + double reverse + empty/singleton/negative ranges
  let stepL acc x = acc * 131 + x
      stepR x acc = acc * 131 + x
      r1 =
        let xs = [1..12]
            ys = map (\x -> x * 3 - 5) xs
            zs = filter (\x -> rem x 2 /= 0) ys
            ws = reverse zs
        in foldl stepL 7 ws
      r1Mat = foldl stepL 7 (materialize (reverse (materialize (filter (\x -> rem x 2 /= 0) (materialize (map (\x -> x * 3 - 5) (materialize [1..12])))))))
      r2 =
        let xs = [-5..5]
            ys = reverse (reverse (map (\x -> x * x + 1) xs))
            zs = filter (\x -> x > 2) ys
        in foldr stepR 11 zs
      r2Mat = foldr stepR 11 (materialize (filter (\x -> x > 2) (materialize (reverse (reverse (materialize (map (\x -> x * x + 1) (materialize [-5..5]))))))))
      rEmpty =
        let xs = [10..1]
            ys = map (\x -> x + 1) xs
            zs = reverse ys
        in (sum zs, product zs, length zs, foldl stepL 99 zs, foldr stepR 99 zs)
      rSingle =
        let xs = [7..7]
            ys = filter (\x -> x == 7) (map (\x -> x) xs)
        in (sum ys, product ys, length ys, foldl stepL 5 ys, foldr stepR 5 ys)
  print (r1 == r1Mat, r2 == r2Mat, rEmpty, rSingle)

  -- 2. Bit-exact IEEE-754 non-associativity under sum / product / foldl / foldr / reverse
  let dFusedL =
        let xs = [1..50]
            ys = map (\i -> 1.0 / fromIntegral (i * i + 1) :: Double) xs
        in sum ys
      dMatL = sum (materialize (map (\i -> 1.0 / fromIntegral (i * i + 1) :: Double) (materialize [1..50])))
      dFusedRev =
        let xs = [1..50]
            ys = reverse (map (\i -> 1.0 / fromIntegral (i * i + 1) :: Double) xs)
        in foldl (\a b -> a + b) 0.0 ys
      dMatRev = foldl (\a b -> a + b) 0.0 (materialize (reverse (materialize (map (\i -> 1.0 / fromIntegral (i * i + 1) :: Double) (materialize [1..50])))))
      fFusedP =
        let xs = [1..12]
            ys = map (\i -> 1.0 + 0.01 * fromIntegral i :: Float) xs
        in product ys
      fMatP = product (materialize (map (\i -> 1.0 + 0.01 * fromIntegral i :: Float) (materialize [1..12])))
  print (f64ToBits dFusedL == f64ToBits dMatL,
         f64ToBits dFusedRev == f64ToBits dMatRev,
         f32ToBits fFusedP == f32ToBits fMatP)

  -- 3. Multi-stage mapFilter, filterMap, concatMap, multi-use let non-duplication
  let mf1 =
        let xs = [1..30]
            ys = filter (\x -> rem x 2 == 0) (map (\x -> x * 3 + 1) xs)
        in (length ys, sum ys)
      mf1Mat =
        let ys = materialize (filter (\x -> rem x 2 == 0) (materialize (map (\x -> x * 3 + 1) (materialize [1..30]))))
        in (length ys, sum ys)
      cm1 =
        let xs = [1..8]
            ys = concatMap (\x -> map (\y -> x * 10 + y) [1..x]) xs
        in (length ys, sum ys, foldr (\a b -> b * 7 + a) 3 ys)
      cm1Mat =
        let ys = materialize (concatMap (\x -> materialize (map (\y -> x * 10 + y) (materialize [1..x]))) (materialize [1..8]))
        in (length ys, sum ys, foldr (\a b -> b * 7 + a) 3 ys)
  print (mf1 == mf1Mat, cm1 == cm1Mat)

  -- 4. Small value-ADT SLoop tail recursion (100,000 iterations) & small MData return-by-value
  let Acc3 s1 s2 s3 = tcoAcc 100000 (Acc3 0 0 0)
  print (s1, s2, s3, retSmallPair 10, retMaybe 5, retMaybe (-1), retEither 8, retEither 7)

  -- 5. Direct primitive quot/rem/Char/Str/Word/Int8..64 + inline strEq + UTF-8 fast path
  let qTests = (quot (-17) 5, rem (-17) 5, quot 17 (-5), rem 17 (-5), quot (-17) (-5), rem (-17) (-5))
      cTests = ('a' < 'b', 'z' <= 'z', 'Z' > 'A', '0' >= '9', 'x' == 'x', 'x' /= 'y', compare 'a' 'z')
      wTests = ((200 :: Word8) > 100, (1000 :: Word16) < 2000, (4000000000 :: Word32) > 100, (-5 :: Int8) < 5, (-1000 :: Int16) < 0, (-100000 :: Int32) < 1, (-1 :: Int64) < 0)
      s0 = ""
      s4 = "abcd"
      s8 = "12345678"
      s9 = "123456789"
      sDyn = strAppend "1234" "5678"
      sEqs = (strEq s0 "", strEq s4 "abcd", not (strEq s4 "abce"), strEq s8 "12345678", not (strEq s8 "12345679"), strEq s9 "123456789", strEq s8 sDyn, strEq sDyn sDyn, s4 < s8, s8 <= s9)
      uAscii = "FastHs_ASCII_fast_path_0123456789_ok!"
      uMix = "Hello 世界 🚀 FastHs 测试!"
      uOk = strEq (strFromChars (strToChars uAscii)) uAscii && strEq (strFromChars (strToChars uMix)) uMix
  print qTests
  print cTests
  print wTests
  print (sEqs, uOk)
