module Main where
import qualified Data.IntMap.Patricia as P
import qualified Data.IntMap as I
import qualified Data.IntMap.Hash as H
import qualified Data.Map as M
import qualified Data.Set as S

check :: Bool -> IO ()
check b = printInt (if b then 1 else 0)

trial :: Int -> Bool
trial seed =
  let f i = rem (i * 613 + seed * 97) 113 - 60
      l = [(f i, i) | i <- [0..seed]]
      r = [(f (2*i), 1000+i) | i <- [0..(150-seed)]]
      a = M.fromList l
      b = M.fromList r
      refU = foldl (\m (k, v) -> M.insertWith (\x y -> y - x) k v m) a (M.toList b)
      refD = foldl (\m k -> M.delete k m) a (M.keys b)
      refI = [(k, v - M.findWithDefault 0 k b) | (k,v) <- M.toList a, M.member k b]
      p = P.fromList l
      q = P.fromList r
      s = S.fromList (M.keys a)
      t = S.fromList (M.keys b)
  in M.unionWith (-) a b == refU && M.difference a b == refD &&
     M.toList (M.intersectionWith (-) a b) == refI &&
     S.toList (S.union s t) == M.keys refU && S.toList (S.difference s t) == M.keys refD &&
     S.toList (S.intersection s t) == map fst refI &&
     P.toList (P.unionWith (-) p q) == M.toList refU &&
     P.toList (P.difference p q) == M.toList refD &&
     P.keys (P.intersection p q) == map fst refI && P.size p == M.size a

main :: IO ()
main = withRegion (128 * 1024 * 1024) $ do
  let lo = shlI 1 63
      hi = lo - 1
      pairs = [(0,1), (lo,2), (-1,3), (hi,4), (1,5), (lo+1,6), (-1,7)]
      p = P.fromListWith (-) pairs
      m = I.fromListWith (-) pairs
      changed = P.adjust (+7) 0 (P.delete lo p)
  check (P.toList p == I.toList m && P.keys p == [lo,lo+1,-1,0,1,hi])
  check (P.lookup 0 changed == Just 8 && P.lookup lo changed == Nothing && P.member lo p)
  check (P.lookup (-1) p == Just 4 && P.size changed == 5 && P.notMember 77 p)
  let values = pairs ++ [(i * 31, i) | i <- [-443..443]]
      tab = H.fromList values
      ref = I.fromList values
      same k = H.lookup k tab == I.lookup k ref && H.lookupGroup k tab == I.lookup k ref
  check (H.size tab == I.size ref && H.capacity tab == 1024 &&
         all same (lo : hi : I.keys ref ++ [-2000..3000]))
  check (H.lookupGroup 1 (H.fromList ([] :: [(Int, Int)])) == Nothing)
  check (all trial [0,1,2,9,30,67,112,113,128,149,150])
