module Main where

import qualified Crypto.Random as R
import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.IntMap as IM
import qualified Data.Sequence as Seq
import qualified Data.Base64 as B64
import qualified Data.Hex as Hex
import qualified Data.Aeson as A
import qualified Data.Text as T
import qualified Data.ByteString.Char8 as BS
import qualified Data.Digest.CRC32 as C32
import qualified Codec.Compression.Zlib as Z
import qualified Data.UUID as U
import qualified Data.Heap as H
import qualified Data.Trie as Tr
import qualified Data.Time.Calendar as Cal
import Data.Word

-- Deterministic property-based verification suite (fixed PRNG seed, zero flakiness).

opaqueList :: [a] -> [a]
opaqueList xs = if length xs >= 0 then xs else []

checkFusionTrial :: R.StdGen -> (Bool, R.StdGen)
checkFusionTrial g0 =
  let (lo, g1) = R.randomRange (-20) 20 g0
      (spanN, g2) = R.randomRange (-5) 60 g1
      hi = lo + spanN
      (mulK, g3) = R.randomRange (-7) 7 g2
      (modK, g4) = R.randomRange 1 7 g3
      f1 x = x * mulK + 3
      p1 x = rem x modK == 0
      f2 x = x * 2 - mulK
      stepL acc x = acc * 31 + x
      stepR x acc = acc * 31 + x
      fused1 =
        let xs = [lo..hi]
            ys = map f1 xs
            zs = filter p1 ys
            ws = map f2 zs
        in (sum ws, length ws, foldl stepL 17 ws, foldr stepR 19 ws)
      mat1 =
        let xs = opaqueList [lo..hi]
            ys = opaqueList (map f1 xs)
            zs = opaqueList (filter p1 ys)
            ws = opaqueList (map f2 zs)
        in (sum ws, length ws, foldl stepL 17 ws, foldr stepR 19 ws)
      fusedRev =
        let xs = [lo..hi]
            ys = reverse (map f1 xs)
            zs = filter p1 ys
        in (foldl stepL 5 zs, foldr stepR 7 zs, length zs)
      matRev =
        let xs = opaqueList [lo..hi]
            ys = opaqueList (reverse (opaqueList (map f1 xs)))
            zs = opaqueList (filter p1 ys)
        in (foldl stepL 5 zs, foldr stepR 7 zs, length zs)
  in (fused1 == mat1 && fusedRev == matRev, g4)

checkMapProps :: R.StdGen -> (Bool, R.StdGen)
checkMapProps g0 =
  let go 0 m im s g = (m, im, s, g)
      go n m im s g =
        let (op, g1) = R.randomRange 0 2 g
            (k,  g2) = R.randomRange 1 40 g1
            (v,  g3) = R.randomRange (-1000) 1000 g2
        in if op == 0 then
             go (n - 1) (M.delete k m) (IM.delete k im) (S.delete k s) g3
           else
             go (n - 1) (M.insert k v m) (IM.insert k v im) (S.insert k s) g3
      (m1, im1, s1, g1) = go 120 M.empty IM.empty S.empty g0
      (m2, _,   s2, g2) = go 80  M.empty IM.empty S.empty g1
      isSorted [] = True
      isSorted [_] = True
      isSorted (a:b:rs) = a < b && isSorted (b:rs)
      mList = M.toList m1
      imList = IM.toList im1
      sList = S.toList s1
      okBasic = mList == imList && map fst mList == sList && isSorted sList &&
                M.size m1 == S.size s1 && IM.size im1 == S.size s1
      okLookup = all (\k -> M.lookup k m1 == IM.lookup k im1 && M.member k m1 == S.member k s1) [1..45]
      u = S.union s1 s2
      inter = S.intersection s1 s2
      diff = S.difference s1 s2
      okSetLaws =
        all (\k -> S.member k u == (S.member k s1 || S.member k s2)) [1..45] &&
        all (\k -> S.member k inter == (S.member k s1 && S.member k s2)) [1..45] &&
        all (\k -> S.member k diff == (S.member k s1 && not (S.member k s2))) [1..45] &&
        S.size u + S.size inter == S.size s1 + S.size s2
  in (okBasic && okLookup && okSetLaws, g2)

checkSeqProps :: R.StdGen -> (Bool, R.StdGen)
checkSeqProps g0 =
  let go 0 sq xs g = (sq, xs, g)
      go n sq xs g =
        let (op, g1) = R.randomRange 0 3 g
            (v,  g2) = R.randomRange 0 999 g1
        in if op == 0 then go (n - 1) (v Seq.<| sq) (v : xs) g2
           else if op == 1 then go (n - 1) (sq Seq.|> v) (xs ++ [v]) g2
           else if op == 2 && not (null xs) then
             let k = rem v (length xs)
                 s1 = Seq.take k sq
                 s2 = Seq.drop k sq
                 (l1, l2) = splitAt k xs
             in go (n - 1) (s2 Seq.>< s1) (l2 ++ l1) g2
           else go (n - 1) (Seq.reverse sq) (reverse xs) g2
      (sqF, xsF, gF) = go 80 Seq.empty [] g0
      ok = Seq.toList sqF == xsF && Seq.length sqF == length xsF &&
           all (\i -> Seq.index sqF i == (xsF !! i)) [0 .. length xsF - 1]
  in (ok, gF)

checkCodecTrial :: R.StdGen -> (Bool, R.StdGen)
checkCodecTrial g0 =
  let (n, g1) = R.randomRange 0 64 g0
      (bs, g2) = R.randomBytes n g1
      raw = let fill _ [] buf = buf
                fill i (b:rest) buf = fill (i+1) rest (primStrPoke buf i (chr (fromIntegral b)))
            in fill 0 bs (primStrAlloc n)
      b64Ok = B64.decodeBase64Bytes (B64.encodeBase64Bytes raw) == Right raw &&
              B64.encodeBase64Bytes raw == strFromChars (B64.encodeBase64 bs) &&
              B64.decodeBase64 (B64.encodeBase64 bs) == Right bs &&
              B64.decodeBase64Url (B64.encodeBase64Url bs) == Right bs
      hexOk = Hex.decodeHex (Hex.encodeHex bs) == Right bs
      txtStr = map (\w -> chr (32 + rem (fromIntegral w) 95)) bs
      bsOk  = BS.unpack (BS.pack txtStr) == txtStr && BS.length (BS.pack txtStr) == n
      txtOk = T.unpack (T.pack txtStr) == txtStr && T.length (T.pack txtStr) == n &&
              (case (txtStr, T.uncons (T.pack txtStr)) of
                 ([], Nothing) -> True
                 (c:cs, Just (c', rest)) -> c == c' && T.unpack rest == cs
                 _ -> False)
      jVal = A.object [("s", A.String txtStr), ("n", A.Number (fromIntegral n)), ("arr", A.Array (map (\w -> A.Number (fromIntegral w)) (take 8 bs)))]
      jOk = A.decodeValue (A.encode jVal) == Right jVal
      zOk = Z.decompressZlib (Z.compressZlib bs) == Right bs &&
            Z.decompressGzip (Z.compressGzip bs) == Right bs
      (u4, g3) = U.nextRandom g2
      uOk = U.fromString (U.toString u4) == Just u4 && U.fromBytes (U.toBytes u4) == Just u4
      (dayOff, g4) = R.randomRange (-50000) 50000 g3
      d = Cal.civilFromDays dayOff
      calOk = Cal.isValidDate d && Cal.daysFromCivil d == dayOff
      (kSplit, g5) = R.randomRange 0 n g4
      (b1, b2) = splitAt kSplit bs
      crcOk = C32.crc32Update (C32.crc32 b1) b2 == C32.crc32 bs &&
              C32.adler32Update (C32.adler32 b1) b2 == C32.adler32 bs
  in (b64Ok && hexOk && bsOk && txtOk && jOk && zOk && uOk && calOk && crcOk, g5)

checkHeapTrieProps :: R.StdGen -> (Bool, R.StdGen)
checkHeapTrieProps g0 =
  let genInts 0 g acc = (acc, g)
      genInts k g acc = let (x, g1) = R.randomRange (-500) 500 g in genInts (k - 1) g1 (x : acc)
      (xs, g1) = genInts 40 g0 []
      sorted = H.heapSort xs
      desc   = H.toDescList (H.fromListMax xs)
      isNonDec [] = True
      isNonDec [_] = True
      isNonDec (a:b:rs) = a <= b && isNonDec (b:rs)
      hOk = length sorted == 40 && isNonDec sorted && reverse desc == sorted
      tr = Tr.fromList [("a", 1), ("ab", 2), ("abc", 3), ("abd", 4), ("b", 5)]
      selected = map abs xs
      dense = Tr.buildDecimalTrie 500 (\i -> elem i selected)
      generic = Tr.fromList (map (\i -> (show i,i)) selected)
      same i = Tr.decimalPrefixMatches i dense == map snd (Tr.prefixMatches (show i) generic)
      trOk = all same [0..501] && Tr.keysWithPrefix "ab" tr == ["ab", "abc", "abd"] &&
             Tr.longestPrefix "abxyz" tr == Just ("ab", 2) &&
             Tr.size (Tr.delete "abc" tr) == 4
  in (hOk && trOk, g1)

runN :: Int -> (R.StdGen -> (Bool, R.StdGen)) -> R.StdGen -> (Bool, R.StdGen)
runN 0 _ g = (True, g)
runN k f g =
  let (ok, g1) = f g
  in if not ok then (False, g1) else runN (k - 1) f g1

main :: IO ()
main = withRegion (64 * 1024 * 1024) $ do
  let g0 = R.mkStdGen 20261211
      (okFusion, g1) = runN 120 checkFusionTrial g0
      (okMap,    g2) = runN 25  checkMapProps g1
      (okSeq,    g3) = runN 25  checkSeqProps g2
      (okCodec,  g4) = runN 60  checkCodecTrial g3
      (okHT,     _)  = runN 30  checkHeapTrieProps g4
  print (okFusion, okMap, okSeq, okCodec, okHT)
