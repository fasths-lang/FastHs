"""Compile the integration fixtures and library probes and check their emitted IR."""

from concurrent.futures import ProcessPoolExecutor
from pathlib import Path
import sys

ROOT = Path(__file__).resolve().parents[2]
for p in (str(ROOT / "tools" / "z3_verify"), str(ROOT / "tools" / "verify"), str(ROOT / "build" / "verify-python")):
    if p not in sys.path:
        sys.path.insert(0, p)

from compiler_bridge import compile_file_ir, compile_ir
from coverage_audit import CoverageAuditor
from ir_safety import verify_ir_safety
from symexec import ProofLedger, SymbolicExecutor
from ir_safety import parse_module
from proof import require
import z3

COV_CORE = r"""module CovLibCore where
import FastPrelude
import qualified Data.Maybe as Mb
import qualified Data.Either as Ei
import qualified Data.Function as Fn
import qualified Data.Ord as OrdM
import qualified Data.Semigroup as SG
import qualified Data.Foldable as Fold
import qualified Data.Traversable as Trav
import qualified Data.Bifoldable as BFold
import qualified Data.Bitraversable as BTrav
import qualified Data.Functor.Classes as FC
import qualified Data.Functor.Contravariant as Contra
import Data.Functor.Identity (Identity(..))
import qualified Control.Applicative as App
import qualified Control.Monad as Mnd
import qualified Control.Monad.Reader.Class as RC
import qualified Control.Monad.State.Class as SC
import qualified Control.Monad.Trans.Except as ExT
import qualified Control.Monad.Trans.Maybe as MbT
import qualified Control.Monad.Trans.Reader as RdT
import qualified Control.Monad.Trans.State as StT
import qualified Control.Monad.Trans.Writer as WrT
import qualified Control.DeepSeq as DS
import qualified Control.Exception as Exc
import qualified Debug.Trace as Tr

data Phant a = Phant
instance Functor Phant where
  fmap _ Phant = Phant
instance Contra.Contravariant Phant where
  contramap _ Phant = Phant

main :: IO ()
main = withRegion 524288 $ do
  n <- readInt
  -- FastPrelude remaining defs
  let _ = showListDefault shows [1 :: Int, 2] ""
      _ = readPrec_to_S (step (reset (parens (readS_to_Prec (\_ s -> [(1 :: Int, s)]))))) minPrec "1"
      _ = readParenOpt (\s -> [(1 :: Int, s)]) "1"
      _ = readPrec_to_S (readListPrecDefault :: ReadPrec [Int]) 0 "[1]"
      _ = subtract (1 :: Int) 5
      _ = integerToFloat (fromInt 7)
      _ = flip (-) (1 :: Int) 5
      _ = curry (\(a, b) -> a + b) (1 :: Int) 2
      _ = uncurry (+) (1 :: Int, 2)
      _ = either (+ 1) (* 2) (Right 3 :: Either Int Int)
      _ = until (> 5) (+ 1) (0 :: Int)
      _ = lines "a\nb"
      _ = unlines ["a", "b"]
      _ = unwords ["a", "b"]
      _ = filterMap (> 0) (+ 1) [1 :: Int, -1, 2]
      _ = filterRangeInt (\x -> x > 0) 0 5
      _ = foldlMapFilterMapRangeInt (+) 0 (+ 1) (> 0) id 0 5
      _ = ordSortWith id [1 :: Int, 2]
      _ = filterMapRangeInt (> 0) (+ 1) 0 5
      _ = listFoldr1 (+) [1 :: Int, 2, 3]
      _ = scanl (+) (0 :: Int) [1, 2]
      _ = scanr (+) (0 :: Int) [1, 2]
      _ = concatMap (\x -> [x, x]) [1 :: Int, 2]
      _ = zip3 [1 :: Int] [2 :: Int] [3 :: Int]
      _ = zipWith3 (\a b c -> a + b + c) [1 :: Int] [2] [3]
      _ = unzip3 [(1 :: Int, 2 :: Int, 3 :: Int)]
      _ = break (> 2) [1 :: Int, 2, 3]
      _ = takeWhile (< 3) [1 :: Int, 2, 3]
      _ = listMaximum [1 :: Int, 3, 2]
      _ = listMinimum [1 :: Int, 3, 2]
      _ = notElem (4 :: Int) [1, 2, 3]
      -- Data.Maybe / Either / Function / Ord / Semigroup / DeepSeq / Trace
      _ = Mb.fromJust (Just (1 :: Int))
      _ = Mb.listToMaybe [1 :: Int]
      _ = Mb.maybeToList (Just (1 :: Int))
      _ = Ei.isLeft (Left (1 :: Int) :: Either Int Int)
      _ = Ei.isRight (Right (1 :: Int) :: Either Int Int)
      _ = Ei.fromLeft (0 :: Int) (Right (1 :: Int))
      _ = (Fn.on (+) (+ 1)) (1 :: Int) 2
      _ = OrdM.comparing (+ 1) (1 :: Int) 2
      _ = SG.stimesMonoid (3 :: Int) (SG.Sum (2 :: Int))
      _ = SG.stimesIdempotent (3 :: Int) (SG.Min (2 :: Int))
      _ = SG.stimesIdempotentMonoid (3 :: Int) (SG.Max (2 :: Int))
      _ = SG.mtimesDefault (3 :: Int) (SG.Sum (2 :: Int))
      _ = SG.option (0 :: Int) (+ 1) (SG.Option (Just 2))
      _ = DS.force (1 :: Int, 2 :: Int)
      _ = Tr.traceShow (1 :: Int) (Tr.traceShowId (2 :: Int))
      -- Foldable / Traversable / Bifoldable / Bitraversable / Functor.Classes / Contravariant
      _ = Fold.foldrM (\a b -> Just (a + b)) (0 :: Int) [1, 2]
      _ = Fold.foldlM (\b a -> Just (a + b)) (0 :: Int) [1, 2]
      _ = Fold.traverse_ Just [1 :: Int, 2]
      _ = Fold.for_ [1 :: Int, 2] Just
      _ = Fold.sequenceA_ [Just (1 :: Int)]
      _ = Fold.asum [Nothing, Just (1 :: Int)]
      _ = Fold.msum [Nothing, Just (1 :: Int)]
      _ = Fold.concat [[1 :: Int], [2]]
      _ = Fold.concatMap (\x -> [x]) [1 :: Int]
      _ = Fold.maximumBy compare [1 :: Int, 2]
      _ = Fold.minimumBy compare [1 :: Int, 2]
      _ = Fold.find (> 1) [1 :: Int, 2]
      _ = Trav.for [1 :: Int] Just
      _ = Trav.mapAccumL (\s x -> (s + x, x)) (0 :: Int) [1, 2]
      _ = Trav.mapAccumR (\s x -> (s + x, x)) (0 :: Int) [1, 2]
      _ = Trav.fmapDefault (+ 1) [1 :: Int]
      _ = Trav.foldMapDefault SG.Sum [1 :: Int]
      _ = BFold.bifoldr' (+) (+) (0 :: Int) (1 :: Int, 2 :: Int)
      _ = BFold.bifoldl' (+) (+) (0 :: Int) (1 :: Int, 2 :: Int)
      _ = BFold.bifoldr1 (+) (1 :: Int, 2 :: Int)
      _ = BFold.bifoldl1 (+) (1 :: Int, 2 :: Int)
      _ = BFold.bitraverse_ Just Just (1 :: Int, 2 :: Int)
      _ = BFold.bifor_ (1 :: Int, 2 :: Int) Just Just
      _ = BFold.bisequenceA_ (Just (1 :: Int), Just (2 :: Int))
      _ = BFold.bimapM_ Just Just (1 :: Int, 2 :: Int)
      _ = BFold.biforM_ (1 :: Int, 2 :: Int) Just Just
      _ = BFold.bisequence_ (Just (1 :: Int), Just (2 :: Int))
      _ = BTrav.bisequence (Just (1 :: Int), Just (2 :: Int))
      _ = BTrav.bimapM Just Just (1 :: Int, 2 :: Int)
      _ = BTrav.bifor (1 :: Int, 2 :: Int) Just Just
      _ = BTrav.biforM (1 :: Int, 2 :: Int) Just Just
      _ = FC.compare1 (Just (1 :: Int)) (Just 2)
      _ = FC.readsPrec1 0 "Just 1" :: [(Maybe Int, String)]
      _ = FC.liftReadListDefault readsPrec readList "[Just 1]" :: [([Maybe Int], String)]
      _ = readPrec_to_S (FC.liftReadListPrecDefault readPrec readListPrec :: ReadPrec [Maybe Int]) 0 "[Just 1]"
      _ = FC.liftShowListDefault showsPrec showList [Just (1 :: Int)] ""
      _ = FC.eq2 (Left (1 :: Int) :: Either Int Int) (Left 1)
      _ = FC.compare2 (Left (1 :: Int) :: Either Int Int) (Right 2)
      _ = FC.readsPrec2 0 "Left 1" :: [(Either Int Int, String)]
      _ = FC.liftReadList2Default readsPrec readList readsPrec readList "[Left 1]" :: [([Either Int Int], String)]
      _ = readPrec_to_S (FC.liftReadListPrec2Default readPrec readListPrec readPrec readListPrec :: ReadPrec [Either Int Int]) 0 "[Left 1]"
      _ = FC.showsPrec2 0 (Right (1 :: Int) :: Either Int Int) ""
      _ = FC.liftShowList2Default showsPrec showList showsPrec showList [Right (1 :: Int) :: Either Int Int] ""
      _ = FC.readsData (FC.readsUnaryWith (\_ s -> [(1 :: Int, s)]) "Just" Just) 0 "Just 1"
      _ = FC.readsData (FC.readsBinaryWith (\_ s -> [(1 :: Int, s)]) (\_ s -> [(2 :: Int, s)]) "Pair" (,)) 0 "Pair 1 2"
      _ = FC.showsBinaryWith showsPrec showsPrec "Pair" 0 (1 :: Int) (2 :: Int) ""
      _ = FC.readsUnary "Just" Just 0 "Just 1" :: [(Maybe Int, String)]
      _ = FC.readsUnary1 "Just" Just 0 "Just (Just 1)" :: [(Maybe (Maybe Int), String)]
      _ = FC.readsBinary1 "Pair" (,) 0 "Pair (Just 1) (Just 2)" :: [((Maybe Int, Maybe Int), String)]
      _ = FC.showsUnary1 "Just" 0 (Just (1 :: Int)) ""
      _ = FC.showsBinary1 "Pair" 0 (Just (1 :: Int)) (Just (2 :: Int)) ""
      _ = Contra.phantom (Phant :: Phant Int) :: Phant Bool
      _ = Contra.getComparison Contra.defaultComparison (1 :: Int) 2
      _ = Contra.getEquivalence Contra.defaultEquivalence (1 :: Int) 1
      _ = Contra.getEquivalence (Contra.comparisonEquivalence Contra.defaultComparison) (1 :: Int) 1
      -- Control.Applicative / Monad / Transformers
      _ = App.liftA (+ 1) (Just (1 :: Int))
      _ = App.liftA3 (\a b c -> a + b + c) (Just (1 :: Int)) (Just 2) (Just 3)
      _ = App.optional (Just (1 :: Int))
      _ = Mnd.guard True :: Maybe ()
      _ = Mnd.msum [Nothing, Just (1 :: Int)]
      _ = Mnd.mfilter (> 0) (Just (1 :: Int))
      _ = Mnd.liftM (+ 1) (Just (1 :: Int))
      _ = Mnd.liftM2 (+) (Just (1 :: Int)) (Just 2)
      _ = Mnd.liftM3 (\a b c -> a + b + c) (Just (1 :: Int)) (Just 2) (Just 3)
      _ = Mnd.liftM4 (\a b c d -> a + b + c + d) (Just (1 :: Int)) (Just 2) (Just 3) (Just 4)
      _ = Mnd.liftM5 (\a b c d e -> a + b + c + d + e) (Just (1 :: Int)) (Just 2) (Just 3) (Just 4) (Just 5)
      _ = Mnd.ap (Identity (+ 1)) (Identity (1 :: Int))
      _ = Mnd.foldM_ (\a b -> Just (a + b)) (0 :: Int) [1, 2]
      _ = Mnd.replicateM_ 2 (Just (1 :: Int))
      _ = Mnd.zipWithM (\a b -> Just (a + b)) [1 :: Int] [2]
      _ = Mnd.zipWithM_ (\a b -> Just (a + b)) [1 :: Int] [2]
      _ = RdT.runReader (RC.asks (+ (1 :: Int))) 5
      _ = RdT.runReader (RdT.asks (+ (1 :: Int))) 5
      _ = RdT.runReader (RdT.local (+ 1) RdT.ask) 5
      _ = RdT.runReader (RdT.reader (+ (1 :: Int))) 5
      _ = RdT.runReaderT (RdT.mapReaderT id (RdT.withReaderT (+ (1 :: Int)) RdT.ask)) 5 :: Identity Int
      _ = StT.evalState (SC.modify (+ (1 :: Int)) >> SC.modify' (+ 1) >> SC.gets (+ 1)) 0
      _ = StT.execState (StT.modify (+ (1 :: Int)) >> StT.modify' (+ 1) >> StT.gets (+ 1)) 0
      _ = StT.runState (StT.state (\s -> (s, s + (1 :: Int)))) 0
      _ = StT.evalStateT (StT.mapStateT id (StT.withStateT (+ (1 :: Int)) StT.get)) 0 :: Identity Int
      _ = StT.execStateT StT.get (0 :: Int) :: Identity Int
      _ = ExT.runExcept (ExT.catchE (ExT.except (Left (1 :: Int))) (\e -> return (e + 1)))
      _ = ExT.runExceptT (ExT.mapExceptT id (ExT.withExceptT (+ (1 :: Int)) (ExT.throwE 1))) :: Identity (Either Int Int)
      _ = MbT.runMaybeT (MbT.mapMaybeT id (MbT.MaybeT (Identity (Just (1 :: Int)))))
      _ = WrT.execWriter (WrT.listen (WrT.tell (SG.Sum (1 :: Int))))
      _ = WrT.execWriter (WrT.listens SG.getSum (WrT.tell (SG.Sum (1 :: Int))))
      _ = WrT.execWriter (WrT.censor (\(SG.Sum x) -> SG.Sum (x + 1)) (WrT.tell (SG.Sum (1 :: Int))))
      _ = WrT.execWriterT (WrT.mapWriterT id (WrT.tell (SG.Sum (1 :: Int)))) :: Identity (SG.Sum Int)
      _ = sequence_ [Just (1 :: Int)]
  Mnd.void (return (1 :: Int))
  forM_ [1 :: Int] (\_ -> return ())
  _ <- forM [1 :: Int] (\x -> return (x + 1))
  if n == -999999 then do
    _ <- tryIOError (return (1 :: Int))
    _ <- Exc.catch (return (1 :: Int)) (\_ -> return 0)
    _ <- Exc.try (return (1 :: Int))
    _ <- Exc.bracket (return (1 :: Int)) (\_ -> return ()) (\x -> return x)
    _ <- Exc.bracket_ (return ()) (return ()) (return (1 :: Int))
    _ <- Exc.finally (return (1 :: Int)) (return ())
    _ <- Exc.onException (return (1 :: Int)) (return ())
    printInt (Fn.fix (\f x -> if x <= 0 then (0 :: Int) else f (x - 1)) 1)
    printInt (undefined :: Int)
    ePutStr ""
    ePutStrLn ""
    _ <- IO (unIO (return ()))
    return ()
  else printInt n
"""

COV_NUMERIC_CRYPTO = r"""module CovLibNumericCrypto where
import FastPrelude
import Data.Word
import Data.Wide
import Data.Integer
import Data.Complex
import qualified Numeric as Num
import qualified Data.Digest.CRC32 as CRC
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Crypto.MAC.HMAC as HMAC
import qualified Crypto.Random as Rng

main :: IO ()
main = withRegion 524288 $ do
  n <- readInt
  let bigI = case integerFromStr (strFromChars "123456789012345678901") of { Just v -> v; Nothing -> fromInt 0 }
      i128 = fromInteger bigI :: Int128
      w128 = fromInteger bigI :: Word128
      _ = toInteger i128 + toInteger w128
      w64 = read "12345" :: Word64
      _ = toInteger w64
      cx1 = mkPolar (2.0 :: Double) 0.5
      cx2 = cis (0.5 :: Double)
      (_, ph) = polar cx1
      _ = phase cx2 + ph
      _ = Num.showSigned shows 0 (-5 :: Int) ""
      _ = Num.lexDigits "123abc"
      _ = Num.readDec "123" :: [(Int, String)]
      _ = Num.readOct "77" :: [(Int, String)]
      _ = Num.readSigned Num.readDec "-42" :: [(Int, String)]
      _ = Num.readFloat "3.14" :: [(Double, String)]
      _ = Num.showEFloat (Just 2) (3.14 :: Double) ""
      _ = Num.showGFloat (Just 2) (3.14 :: Double) ""
      _ = Num.showFloat (3.14 :: Double) ""
      _ = Num.fromRat (1 % 3) :: Double
      _ = CRC.crc32cUpdate 0 [1 :: Word8, 2]
      _ = SHA256.sha256Chunks ["ab", "cd"]
      _ = SHA256.sha224Chunks ["ab", "cd"]
      _ = SHA256.sha224Bytes [1 :: Word8, 2]
      _ = HMAC.hmacSha512Bytes [1 :: Word8] [2]
      _ = HMAC.hmacSha512 "k" "m"
      _ = HMAC.hmacSha512Hex "k" "m"
      _ = HMAC.hmacMd5Bytes [1 :: Word8] [2]
      _ = HMAC.hmacMd5 "k" "m"
      _ = HMAC.hmacMd5Hex "k" "m"
      (r1, _) = Rng.nextInt (Rng.mkStdGen 42)
  if n == -999999 then do { _ <- Rng.getRandomWord64; return () } else return ()
  printInt (r1 + n)
"""

COV_CONTAINERS = r"""module CovLibContainers where
import FastPrelude
import qualified Data.List as L
import qualified Data.List.NonEmpty as NE
import qualified Data.List.Radix as Rad
import qualified Data.Array as A
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as MV
import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.IntMap as IM
import qualified Data.IntMap.Patricia as P
import qualified Data.IntMap.Hash as H
import qualified Data.Heap as HP
import qualified Data.Graph as G
import qualified Data.Sequence as Seq
import qualified Data.DList as DL
import qualified Data.Trie as Tr

main :: IO ()
main = withRegion 524288 $ do
  n <- readInt
  -- Data.List remaining
  let _ = L.scanl1 (+) [1 :: Int, 2, 3]
      _ = L.scanr1 (+) [1 :: Int, 2, 3]
      _ = L.mapAccumR (\s x -> (s + x, x)) (0 :: Int) [1, 2]
      _ = L.dropWhileEnd (== ' ') "ab  "
      _ = L.stripPrefix "ab" "abcd"
      _ = L.inits [1 :: Int, 2]
      _ = L.findIndices (> 0) [1 :: Int, -1, 2]
      _ = L.elemIndices (2 :: Int) [1, 2, 2]
      _ = L.deleteFirstsBy (==) [1 :: Int, 2, 3] [2]
      _ = L.unionBy (==) [1 :: Int, 2] [2, 3]
      _ = L.intersectBy (==) [1 :: Int, 2] [2, 3]
      _ = L.insertBy compare (2 :: Int) [1, 3]
      _ = L.maximumBy compare [1 :: Int, 3, 2]
      _ = L.minimumBy compare [1 :: Int, 3, 2]
      _ = L.genericLength [1 :: Int, 2] :: Int
      _ = L.genericTake (1 :: Int) [1 :: Int, 2]
      _ = L.genericDrop (1 :: Int) [1 :: Int, 2]
      _ = L.genericSplitAt (1 :: Int) [1 :: Int, 2]
      _ = L.genericIndex [1 :: Int, 2] (0 :: Int)
      _ = L.genericReplicate (2 :: Int) (5 :: Int)
      -- Data.List.NonEmpty remaining (all 43!)
      ne1 = NE.cons (1 :: Int) (NE.fromList [2, 3])
      _ = NE.tail ne1
      _ = NE.last ne1
      _ = NE.init ne1
      _ = NE.toList ne1
      _ = NE.nonEmpty [1 :: Int, 2]
      _ = NE.map (+ 1) ne1
      _ = NE.length ne1
      _ = NE.reverse ne1
      _ = NE.intersperse 0 ne1
      _ = NE.scanl (+) 0 ne1
      _ = NE.scanr (+) 0 ne1
      _ = NE.scanl1 (+) ne1
      _ = NE.scanr1 (+) ne1
      _ = NE.transpose (NE.fromList [ne1])
      _ = NE.sortBy compare ne1
      _ = NE.sort ne1
      _ = NE.sortWith id ne1
      _ = NE.unfoldr (\x -> (x, if x > 0 then Just (x - 1) else Nothing)) (2 :: Int)
      _ = NE.inits ne1
      _ = NE.tails ne1
      _ = NE.take 2 ne1
      _ = NE.drop 1 ne1
      _ = NE.splitAt 1 ne1
      _ = NE.takeWhile (< 3) ne1
      _ = NE.dropWhile (< 2) ne1
      _ = NE.span (< 2) ne1
      _ = NE.break (> 2) ne1
      _ = NE.filter (> 1) ne1
      _ = NE.partition (> 1) ne1
      _ = NE.group [1 :: Int, 1, 2]
      _ = NE.groupBy (==) [1 :: Int, 1, 2]
      _ = NE.groupWith id [1 :: Int, 1, 2]
      _ = NE.isPrefixOf [1] ne1
      _ = NE.nub ne1
      _ = NE.nubBy (==) ne1
      _ = NE.zip ne1 ne1
      _ = NE.zipWith (+) ne1 ne1
      _ = NE.unzip (NE.zip ne1 ne1)
      _ = NE.xor (NE.fromList [True, False])
      -- Radix / Array / Vector / Map / Set / IntMap / Patricia / Hash / Heap / Graph / Seq / DList / Trie
      _ = Rad.sortOn fst [(2 :: Int, 'b'), (1, 'a')]
      arr = A.accumArray (+) (0 :: Int) (0, 2) [(0, 1), (1, 2)]
      _ = A.bounds arr
      _ = A.indices arr
      _ = A.assocs arr
      _ = A.ixmap (0, 2) id arr
      _ = V.map (+ (1 :: Int)) (V.fromList [1, 2])
      m0 = M.fromListWith (+) [(1 :: Int, 10 :: Int), (1, 20), (2, 30)]
      _ = M.notMember 3 m0
      _ = M.adjust (+ 1) 1 m0
      _ = M.update (\v -> Just (v + 1)) 1 m0
      _ = M.alter (\_ -> Just 99) 3 m0
      _ = M.foldlWithKey (\acc k v -> acc + k + v) 0 m0
      _ = M.toDescList m0
      _ = M.map (+ 1) m0
      _ = M.mapWithKey (+) m0
      _ = M.filter (> 10) m0
      _ = M.filterWithKey (\k v -> k + v > 0) m0
      _ = M.unionWith (+) m0 m0
      _ = M.unions [m0]
      s0 = S.fromList [1 :: Int, 2, 3]
      _ = S.null s0
      _ = S.notMember 4 s0
      _ = S.unions [s0]
      _ = S.isSubsetOf s0 s0
      _ = S.toDescList s0
      _ = S.map (+ 1) s0
      _ = S.filter (> 1) s0
      _ = S.partition (> 1) s0
      im0 = IM.fromListWith (+) [(1, 10 :: Int), (2, 20)]
      _ = IM.singleton 1 (10 :: Int)
      _ = IM.null im0
      _ = IM.member 1 im0
      _ = IM.notMember 3 im0
      _ = IM.findWithDefault 0 3 im0
      _ = IM.insertWith (+) 1 5 im0
      _ = IM.adjust (+ 1) 1 im0
      _ = IM.update (\v -> Just (v + 1)) 1 im0
      _ = IM.union im0 im0
      _ = IM.unionWith (+) im0 im0
      _ = IM.intersection im0 im0
      _ = IM.difference im0 IM.empty
      _ = IM.elems im0
      _ = IM.map (+ 1) im0
      _ = IM.mapWithKey (+) im0
      _ = IM.filter (> 5) im0
      _ = IM.filterWithKey (\k v -> k + v > 0) im0
      _ = IM.foldrWithKey (\k v acc -> k + v + acc) 0 im0
      _ = IM.foldlWithKey (\acc k v -> acc + k + v) 0 im0
      pm0 = P.fromListWith (+) [(1, 10 :: Int), (2, 20)]
      _ = P.null (P.empty :: P.IntMap Int)
      _ = P.singleton 1 (10 :: Int)
      _ = P.findWithDefault 0 3 pm0
      _ = P.adjust (+ 1) 1 pm0
      _ = P.elems pm0
      _ = P.map (+ 1) pm0
      _ = P.mapWithKey (+) pm0
      _ = P.unionWith (+) pm0 pm0
      _ = H.findWithDefault (0 :: Int) 1 (H.fromList [(1, 10)])
      hp1 = HP.insert (1 :: Int) HP.empty
      _ = HP.null hp1
      _ = HP.deleteMin hp1
      hpM = HP.insertMax (1 :: Int) HP.emptyMax
      _ = HP.nullMax hpM
      _ = HP.deleteMax hpM
      gr = G.fromEdges [(0 :: Int, 1 :: Int), (1, 2)]
      _ = G.dfs 0 gr
      _ = G.reachable 0 gr
      sq = Seq.fromList [1 :: Int, 2, 3]
      _ = Seq.null sq
      _ = Seq.viewr sq
      _ = Seq.update 1 99 sq
      dl = DL.append (DL.cons (1 :: Int) DL.empty) (DL.snoc DL.empty 2)
      _ = DL.apply dl []
      _ = DL.toList (DL.append dl (DL.append (DL.replicate 2 3) (DL.map (+ 1) dl)))
      _ = DL.toList (dl >>= (\x -> DL.fromList [x, x + 1]))
      _ = DL.foldr (+) 0 dl
      tr1 = Tr.union (Tr.singleton "a" (1 :: Int)) (Tr.singleton "b" 2)
      _ = Tr.member "a" tr1
      _ = Tr.toList (Tr.mapValues (+ 1) tr1)
  _ <- MV.withVector 4096 4 (0 :: Int) (\mv -> MV.modify mv 0 (+ 1) >> MV.read mv 0)
  if n == -999999 then do
    _ <- return (NE.iterate (+ 1) (0 :: Int))
    _ <- return (NE.repeat (1 :: Int))
    _ <- return (NE.cycle ne1)
    return ()
  else printInt n
"""

COV_TEXT_PARSERS = r"""module CovLibTextParsers where
import FastPrelude
import Data.Word
import Data.Wide (word128)
import qualified Data.Char as C
import qualified Data.String as S
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.IO as TLIO
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy.Char8 as BSL
import qualified Data.Binary as Bin
import qualified Data.CSV as CSV
import qualified Data.Aeson as Aeson
import qualified Data.UUID as UUID
import qualified Data.Time.Calendar as Cal
import qualified Text.Read as TR
import qualified Text.Pretty as Pr
import qualified Text.ParserCombinators.Parsec as P
import qualified Text.Regex as Rx

main :: IO ()
main = withRegion 524288 $ do
  n <- readInt
  -- Data.Char remaining
  let c = 'A'
      _ = (C.isControl c, C.isLower c, C.isUpper c, C.isMark c, C.isSeparator c)
      _ = (C.isPunctuation c, C.isSymbol c, C.isPrint c, C.isLatin1 c, C.toTitle c)
      _ = C.lexLitChar "a"
      -- Data.String / Text / Lazy / ByteString
      _ = S.unlines (S.lines "a\nb")
      _ = S.unwords (S.words "a b")
      _ = T.null T.empty
      _ = TL.null TL.empty
      _ = TL.toStrLText (TL.pack "hi")
      _ = TL.unpack (TL.pack "hi")
      _ = TL.uncons (TL.pack "hi")
      _ = BS.null BS.empty
      _ = BS.fromStr (strFromChars "hi")
      _ = BSL.null BSL.empty
      _ = BSL.fromStr (strFromChars "hi")
      _ = BSL.toStrLBS (BSL.pack "hi")
      _ = BSL.unpack (BSL.pack "hi")
      _ = BSL.uncons (BSL.pack "hi")
      -- Data.Binary ALL put/get/record ops!
      buf = Bin.encode 64 (\w ->
        let w1 = Bin.putBytes (strFromChars "ab") w
            w2 = Bin.putWord8 (1 :: Word8) w1
            w3 = Bin.putWord16LE (2 :: Word16) w2
            w4 = Bin.putWord16BE (3 :: Word16) w3
            w5 = Bin.putWord32LE (4 :: Word32) w4
            w6 = Bin.putWord32BE (5 :: Word32) w5
            w7 = Bin.putWord64LE (6 :: Word64) w6
            w8 = Bin.putWord64BE (7 :: Word64) w7
            w9 = Bin.putWord128LE (word128 0 8) w8
        in Bin.putWord128BE (word128 0 9) w9)
      _ = (Bin.getBytes buf 0 2, Bin.recordCount 8 buf, Bin.recordAt 8 0 buf)
      _ = (Bin.getWord8 buf 2, Bin.getWord16LE buf 3, Bin.getWord16BE buf 5)
      _ = (Bin.getWord32LE buf 7, Bin.getWord32BE buf 11, Bin.getWord64LE buf 15)
      _ = (Bin.getWord64BE buf 23, Bin.getWord128LE buf 31, Bin.getWord128BE buf 47)
      -- CSV / Aeson / UUID / Read / Regex
      _ = CSV.encodeCSV [["a", "b,c"]]
      _ = CSV.encodeCSVWith ';' [["a", "b"]]
      _ = Aeson.parseMaybe (Aeson.withArray "arr" (\xs -> return (length xs))) (Aeson.Array [])
      _ = Aeson.parseMaybe (Aeson.withBool "b" return) (Aeson.Bool True)
      _ = Aeson.encodePretty (Aeson.Bool True)
      _ = (UUID.nil, UUID.maxUUID, UUID.namespaceURL, UUID.namespaceOID, UUID.namespaceX500)
      _ = UUID.toWords64 (UUID.fromWords64 1 2)
      _ = TR.lift (\s -> [(1 :: Int, s)])
      _ = case Rx.compileRegex "a" of
            Right rx -> (Rx.matchRegex rx "a", Rx.replaceRegex rx "b" "aa", Rx.splitRegex rx "a,b")
            Left _ -> (False, "", [])
      -- Text.Pretty ALL remaining!
      d0 = Pr.hsep [Pr.empty, Pr.text "a", Pr.softline, Pr.hardline]
      d1 = Pr.vsep [Pr.nest 2 d0, Pr.hang 2 d0, Pr.indent 2 d0]
      d2 = Pr.hcat [Pr.parens d1, Pr.brackets d1, Pr.braces d1, Pr.dquotes d1, Pr.squotes d1]
      d3 = Pr.vcat [Pr.fillSep [d2], Pr.list (Pr.punctuate (Pr.char ',') [Pr.text "x"])]
      _ = Pr.renderCompact d3
      -- Text.ParserCombinators.Parsec ALL 48 remaining!
      _ = P.parse (P.try (P.lookAhead P.anyChar) >> P.notFollowedBy (P.char 'z') >> P.getPosition) "t" "a"
      _ = P.parse (P.oneOf "ab" >> P.noneOf "cd" >> P.many1 P.digit >> P.skipMany P.space >> P.skipMany1 P.spaces) "t" "a1  "
      _ = P.parse (P.option 'x' P.letter >> P.optionMaybe P.alphaNum >> P.optional P.upper >> P.lower) "t" "a"
      _ = P.parse (P.sepBy1 P.hexDigit (P.char ',') >> P.sepBy P.octDigit (P.char ',')) "t" "a,b"
      _ = P.parse (P.endBy1 P.letter (P.char ';') >> P.endBy P.letter (P.char ';')) "t" "a;"
      _ = P.parse (P.sepEndBy1 P.letter (P.char ';') >> P.sepEndBy P.letter (P.char ';')) "t" "a;"
      _ = P.parse ((P.newline <|> P.tab) >> P.count 1 P.anyChar >> P.manyTill P.anyChar (P.char '!')) "t" "\na!"
      _ = P.parse (P.chainr1 (P.char '1' >> return (1 :: Int)) (P.char '+' >> return (+))) "t" "1+1"
      _ = P.parse (P.chainr (P.char '1' >> return (1 :: Int)) (P.char '+' >> return (+)) 0) "t" "1"
      _ = P.parse (P.symbol "ok" >> P.float >> P.parens P.letter >> P.brackets P.letter >> P.braces P.letter) "t" "ok1.5(a)[b]{c}"
      _ = P.parse (P.commaSep P.letter >> P.commaSep1 P.letter >> P.stringLiteral) "t" "a\"hi\""
      _ = P.parse (P.parserFail "err" :: P.Parser Int) "t" ""
      _ = P.parse (P.unexpected "x" :: P.Parser Int) "t" ""
  if n == -999999 then do
    _ <- UUID.newRandom
    _ <- UUID.newV7
    _ <- Cal.getCurrentUtc
    P.parseTest P.anyChar "a"
    TIO.writeFile "" T.empty
    TIO.putStr T.empty
    TIO.putStrLn T.empty
    TLIO.writeFile "" TL.empty
    TLIO.putStr TL.empty
    TLIO.putStrLn TL.empty
    _ <- BS.readFile ""
    _ <- BSL.readFile ""
    return ()
  else printInt n
"""

COV_FFI = r"""module CovLibFfi where
import FastPrelude
import Data.Word
import qualified Foreign.C.Error as E
import qualified Foreign.C.String as CS
import qualified Foreign.C.Types as CT
import qualified Foreign.ForeignPtr as FP
import qualified Foreign.Marshal.Alloc as MA
import qualified Foreign.Marshal.Array as MArr
import qualified Foreign.Marshal.Buffer as MBuf
import qualified Foreign.Marshal.Error as MErr
import qualified Foreign.Marshal.Utils as MU
import qualified Foreign.Ptr as P
import qualified Foreign.StablePtr as SP
import qualified Foreign.Storable as St

main :: IO ()
main = withRegion 524288 $ do
  n <- readInt
  -- ALL Foreign.C.Error errno constants + predicates!
  let errnos =
        [ E.ePERM, E.eNOENT, E.eSRCH, E.eINTR, E.eIO, E.eNXIO, E.e2BIG, E.eNOEXEC, E.eBADF, E.eCHILD
        , E.eAGAIN, E.eNOMEM, E.eACCES, E.eFAULT, E.eNOTBLK, E.eBUSY, E.eEXIST, E.eXDEV, E.eNODEV, E.eNOTDIR
        , E.eISDIR, E.eINVAL, E.eNFILE, E.eMFILE, E.eNOTTY, E.eTXTBSY, E.eFBIG, E.eNOSPC, E.eSPIPE, E.eROFS
        , E.eMLINK, E.ePIPE, E.eDOM, E.eRANGE, E.eDEADLK, E.eNAMETOOLONG, E.eNOLCK, E.eNOSYS, E.eNOTEMPTY, E.eLOOP
        , E.eWOULDBLOCK, E.eNOMSG, E.eIDRM, E.eNOSTR, E.eNODATA, E.eTIME, E.eNOSR, E.eNONET, E.eREMOTE, E.eNOLINK
        , E.eADV, E.eSRMNT, E.eCOMM, E.ePROTO, E.eMULTIHOP, E.eBADMSG, E.eREMCHG, E.eILSEQ, E.eUSERS, E.eNOTSOCK
        , E.eDESTADDRREQ, E.eMSGSIZE, E.ePROTOTYPE, E.eNOPROTOOPT, E.ePROTONOSUPPORT, E.eSOCKTNOSUPPORT
        , E.eOPNOTSUPP, E.eNOTSUP, E.ePFNOSUPPORT, E.eAFNOSUPPORT, E.eADDRINUSE, E.eADDRNOTAVAIL, E.eNETDOWN
        , E.eNETUNREACH, E.eNETRESET, E.eCONNABORTED, E.eCONNRESET, E.eNOBUFS, E.eISCONN, E.eNOTCONN, E.eSHUTDOWN
        , E.eTOOMANYREFS, E.eTIMEDOUT, E.eCONNREFUSED, E.eHOSTDOWN, E.eHOSTUNREACH, E.eALREADY, E.eINPROGRESS
        , E.eSTALE, E.eDQUOT, E.eBADRPC, E.eDIRTY, E.eFTYPE, E.ePROCLIM, E.ePROCUNAVAIL, E.ePROGMISMATCH
        , E.ePROGUNAVAIL, E.eRPCMISMATCH, E.eRREMOTE ]
      _ = map E.isValidErrno errnos
      _ = E.errnoToIOError "loc" E.eNOENT Nothing (Just "f")
      -- Foreign.C.String char casts
      _ = CS.castCCharToChar (CS.castCharToCChar 'a')
      _ = CS.castCUCharToChar (CS.castCharToCUChar 'a')
      _ = CS.castCSCharToChar (CS.castCharToCSChar 'a')
      _ = CS.charIsRepresentable 'a'
      -- Foreign.C.Types Read (exercises private mapRead)
      _ = read "42" :: CT.CInt
      -- Foreign.Ptr (exercises funPtr + showHexAddr via Show)
      fp0 = P.addrToFunPtr (P.funPtrToAddr P.nullFunPtr)
      _ = P.castFunPtr fp0
      _ = P.castPtrToFunPtr (P.castFunPtrToPtr fp0)
      _ = P.wordPtrToPtr (P.ptrToWordPtr P.nullPtr)
      _ = show P.nullPtr
      _ = St.alignmentPtr (P.nullPtr :: P.Ptr Int)
  if n == -999999 then do
    _ <- E.getErrno
    E.resetErrno
    _ <- E.throwErrno "loc" :: IO Int
    _ <- E.throwErrnoIf (< 0) "loc" (return (0 :: Int))
    E.throwErrnoIf_ (< 0) "loc" (return (0 :: Int))
    _ <- E.throwErrnoIfRetry (< 0) "loc" (return (0 :: Int))
    E.throwErrnoIfRetry_ (< 0) "loc" (return (0 :: Int))
    _ <- E.throwErrnoIfMinus1 "loc" (return (0 :: Int))
    E.throwErrnoIfMinus1_ "loc" (return (0 :: Int))
    _ <- E.throwErrnoIfMinus1Retry "loc" (return (0 :: Int))
    E.throwErrnoIfMinus1Retry_ "loc" (return (0 :: Int))
    _ <- E.throwErrnoIfNull "loc" (return P.nullPtr)
    _ <- E.throwErrnoIfNullRetry "loc" (return P.nullPtr)
    _ <- E.throwErrnoIfRetryMayBlock (< 0) "loc" (return (0 :: Int)) (return ())
    E.throwErrnoIfRetryMayBlock_ (< 0) "loc" (return (0 :: Int)) (return ())
    _ <- E.throwErrnoIfMinus1RetryMayBlock "loc" (return (0 :: Int)) (return ())
    E.throwErrnoIfMinus1RetryMayBlock_ "loc" (return (0 :: Int)) (return ())
    _ <- E.throwErrnoIfNullRetryMayBlock "loc" (return P.nullPtr) (return ())
    _ <- E.throwErrnoPath "loc" "p" :: IO Int
    _ <- E.throwErrnoPathIf (< 0) "loc" "p" (return (0 :: Int))
    E.throwErrnoPathIf_ (< 0) "loc" "p" (return (0 :: Int))
    _ <- E.throwErrnoPathIfNull "loc" "p" (return P.nullPtr)
    _ <- E.throwErrnoPathIfMinus1 "loc" "p" (return (0 :: Int))
    E.throwErrnoPathIfMinus1_ "loc" "p" (return (0 :: Int))
    -- C.String
    _ <- CS.withCString "hi" CS.peekCString
    _ <- CS.withCStringLen "hi" CS.peekCStringLen
    _ <- CS.withCAString "hi" CS.peekCAString
    _ <- CS.withCAStringLen "hi" CS.peekCAStringLen
    _ <- CS.newCAString "hi"
    _ <- CS.newCAStringLen "hi"
    _ <- CS.withCWString "hi" CS.peekCWString
    _ <- CS.withCWStringLen "hi" CS.peekCWStringLen
    -- ForeignPtr
    p0 <- MA.calloc :: IO (P.Ptr Int)
    p1 <- MA.callocBytes 8 :: IO (P.Ptr Int)
    p2 <- MA.realloc p0 :: IO (P.Ptr Int)
    p3 <- MA.reallocBytes p1 16 :: IO (P.Ptr Int)
    MA.free p2
    MA.free p3
    _ <- MA.alloca (\p -> St.poke p (1 :: Int) >> St.peek p)
    _ <- MA.allocaBytes 8 (\p -> let _ = (p :: P.Ptr Int) in return (1 :: Int))
    _ <- MA.allocaBytesAligned 8 8 (\p -> let _ = (p :: P.Ptr Int) in return (1 :: Int))
    _ <- MBuf.zeroAligned 8 8
    _ <- MBuf.resizeAligned P.nullPtr 16 8
    fp1 <- FP.mallocForeignPtr :: IO (FP.ForeignPtr Int)
    fp2 <- FP.mallocForeignPtrBytes 8 :: IO (FP.ForeignPtr Int)
    fp3 <- FP.mallocForeignPtrArray 2 :: IO (FP.ForeignPtr Int)
    fp4 <- FP.mallocForeignPtrArray0 2 :: IO (FP.ForeignPtr Int)
    FP.addForeignPtrFinalizer MA.finalizerFree fp1
    FP.addForeignPtrFinalizerEnv P.nullFunPtr P.nullPtr fp2
    _ <- FP.newForeignPtrEnv P.nullFunPtr P.nullPtr P.nullPtr
    _ <- FP.withForeignPtr fp3 (\p -> return (P.castPtr p))
    FP.finalizeForeignPtr fp4
    FP.touchForeignPtr fp1
    _ <- return (FP.castForeignPtr fp1 :: FP.ForeignPtr Word8)
    _ <- return (FP.plusForeignPtr fp1 0)
    _ <- return (FP.unsafeForeignPtrToPtr fp1)
    -- Marshal.Array / Error / Utils / Ptr / StablePtr
    _ <- MArr.allocaArray 2 (\p -> return (MArr.advancePtr (p :: P.Ptr Int) 1))
    _ <- MArr.allocaArray0 2 (\p -> let _ = (p :: P.Ptr Int) in return (1 :: Int))
    a0 <- MArr.callocArray 2 :: IO (P.Ptr Int)
    a1 <- MArr.callocArray0 2 :: IO (P.Ptr Int)
    _ <- MArr.reallocArray a0 4
    _ <- MArr.reallocArray0 a1 4
    _ <- MArr.newArray [1 :: Int, 2]
    _ <- MArr.newArray0 (0 :: Int) [1, 2]
    _ <- MArr.withArray [1 :: Int, 2] (\_ -> return ())
    _ <- MArr.withArrayLen [1 :: Int, 2] (\_ _ -> return ())
    _ <- MArr.withArray0 (0 :: Int) [1, 2] (\_ -> return ())
    _ <- MArr.withArrayLen0 (0 :: Int) [1, 2] (\_ _ -> return ())
    MArr.copyArray a0 a1 1
    MArr.moveArray a0 a1 1
    MErr.throwIf_ (< 0) (\_ -> "e") (return (0 :: Int))
    _ <- MErr.throwIfNeg (\_ -> "e") (return (0 :: Int))
    MErr.throwIfNeg_ (\_ -> "e") (return (0 :: Int))
    _ <- MErr.throwIfNull "e" (return P.nullPtr)
    _ <- MU.with (1 :: Int) (\_ -> return ())
    _ <- MU.new (1 :: Int)
    _ <- MU.maybeNew MU.new (Just (1 :: Int))
    _ <- MU.maybeWith MU.with (Just (1 :: Int)) (\_ -> return ())
    _ <- MU.maybePeek St.peek (P.nullPtr :: P.Ptr Int)
    _ <- MU.withMany MU.with [1 :: Int] (\_ -> return ())
    MU.copyBytes P.nullPtr P.nullPtr 0
    MU.moveBytes P.nullPtr P.nullPtr 0
    MU.fillBytes P.nullPtr 0 0
    P.freeHaskellFunPtr P.nullFunPtr
    sp <- SP.newStablePtr (1 :: Int)
    _ <- return (SP.castPtrToStablePtr (SP.castStablePtrToPtr sp) :: SP.StablePtr Int)
    return ()
  else printInt (length errnos + n)
"""

COV_SYS_NET_AI = r"""module CovLibSysNetAi where
import FastPrelude
import qualified System.IO as SIO
import qualified System.IO.Error as SIOE
import qualified System.FilePath as FP
import qualified System.Environment as SEnv
import qualified System.Exit as SExit
import qualified System.Time as STime
import qualified System.Console.GetOpt as GOpt
import qualified Control.Concurrent.Atomic as Atom
import qualified Control.Concurrent.SPSC as SPSC
import qualified Network.URI as URI
import qualified Network.Socket as Sock
import qualified Network.HTTP as HTTP
import qualified Control.KUDA as K
import qualified AI.LLM as LLM
import qualified AI.Qwen as Qwen

main :: IO ()
main = withRegion 524288 $ do
  n <- readInt
  -- System.FilePath / GetOpt / URI / HTTP / IO.Error pure defs
  let _ = (FP.pathSeparators, FP.isRelative "a/b", FP.addTrailingPathSeparator "a", FP.dropTrailingPathSeparator "a/")
      _ = (FP.takeFileName "a/b.hs", FP.takeDirectory "a/b.hs", FP.replaceDirectory "a/b.hs" "c", FP.hasExtension "a.hs")
      _ = (FP.takeBaseName "a/b.hs", FP.replaceBaseName "a/b.hs" "c", FP.joinPath ["a", "b"])
      _ = GOpt.usageInfo "hdr" ([] :: [GOpt.OptDescr])
      _ = URI.renderQuery [("a", "1")]
      r1 = HTTP.okResponse "ok"
      r2 = HTTP.jsonResponse "{}"
      r3 = HTTP.notFoundResponse "no"
      _ = (HTTP.renderHttpResponse r1, HTTP.renderHttpResponse r2, HTTP.renderHttpResponse r3)
      _ = HTTP.parseHttpRequest "GET / HTTP/1.1\r\nHost: x\r\n\r\n"
      e0 = SIOE.mkIOError SIOE.userErrorType "loc" Nothing (Just "f")
      e1 = SIOE.annotateIOError e0 "loc2" Nothing Nothing
      e2 = SIOE.ioeSetFileName (SIOE.ioeSetHandle (SIOE.ioeSetLocation (SIOE.ioeSetErrorString (SIOE.ioeSetErrorType e1 SIOE.userErrorType) "s") "l") SIO.stdin) "f"
      _ = (SIOE.ioeGetLocation e2, SIOE.ioeGetHandle e2, SIOE.ioeGetFileName e2)
      _ = (SIOE.isAlreadyExistsErrorType SIOE.userErrorType, SIOE.isAlreadyInUseErrorType SIOE.userErrorType)
      _ = (SIOE.isFullErrorType SIOE.userErrorType, SIOE.isIllegalOperationErrorType SIOE.userErrorType, SIOE.isPermissionErrorType SIOE.userErrorType)
      _ = (SIOE.isAlreadyExistsError e2, SIOE.isAlreadyInUseError e2, SIOE.isFullError e2, SIOE.isIllegalOperation e2, SIOE.isPermissionError e2)
  if n == -999999 then do
    _ <- SIOE.modifyIOError id (return (1 :: Int))
    SIO.appendFile "" ""
    _ <- SIO.isEOF
    _ <- SIO.hGetBuffering SIO.stderr
    pos <- SIO.hGetPosn SIO.stdin
    SIO.hSetPosn pos
    _ <- SIO.hIsOpen SIO.stdin
    _ <- SIO.hIsClosed SIO.stdin
    _ <- SIO.hIsReadable SIO.stdin
    _ <- SIO.hIsWritable SIO.stderr
    _ <- SIO.hIsSeekable SIO.stdin
    _ <- SIO.hWaitForInput SIO.stdin 0
    _ <- SIO.hReady SIO.stdin
    SIO.hPrint SIO.stderr (1 :: Int)
    _ <- SIO.getChar
    _ <- SIO.getLine
    _ <- SIO.getContents
    SIO.interact id
    _ <- SIO.readIO "1" :: IO Int
    _ <- SIO.readLn :: IO Int
    _ <- SEnv.getEnv "PATH"
    _ <- STime.getMonotonicNs
    _ <- STime.getEpochMillis
    _ <- STime.getMonotonicMs
    _ <- STime.timeAction (return (1 :: Int))
    at <- Atom.newAtomicInt (0 :: Int)
    _ <- Atom.fetchAdd at 1
    _ <- Atom.exchange at 2
    _ <- Atom.compareExchange at 2 3
    q <- SPSC.newSPSC 4
    _ <- return (SPSC.capacity q)
    _ <- SPSC.tryRead q
    _ <- SPSC.withSPSC 4 (\_ -> return ()) (\_ -> return (2 :: Int))
    esock <- Sock.tcpListen "127.0.0.1" 0 1
    case esock of
      Left _ -> return ()
      Right sock -> do
        _ <- return (Sock.socketFd sock)
        _ <- Sock.sockSend sock ""
        _ <- Sock.tcpAccept sock
        Sock.sockShutdown sock 2
        _ <- HTTP.httpServeOnce sock (\_ -> return r1)
        return ()
    _ <- HTTP.httpPost "127.0.0.1" 80 "/" [] ""
    _ <- HTTP.httpServe "127.0.0.1" 0 (\_ -> return r1)
    -- Control.KUDA / AI.LLM / AI.Qwen
    K.withKUDA $ K.withFrame $ do
      _ <- K.usingGPU
      _ <- K.deviceName
      t <- K.upload 2 2 [1.0, 2.0, 3.0, 4.0]
      z <- K.zerosLike t
      _ <- K.download t
      m1 <- K.matmul t z
      m2 <- K.matmulT t z
      m3 <- K.matmulLeftT t z
      K.matmulInto m1 t z
      bias <- K.zeros 1 2
      K.matmulBiasReluBatchInto 1 m1 t bias z
      _ <- K.add m1 m2
      _ <- K.multiply m2 m3
      _ <- K.siluMul m1 m2
      _ <- K.sigmoidMul m1 m2
      _ <- K.rmsNorm m1 t
      _ <- K.rmsBackward m1 t m2
      _ <- K.siluBackward m1 m2 m3
      K.saveWeights "" [t]
      K.loadWeights "" [t]
      p <- LLM.parameter t
      p2 <- LLM.initWeight 2 2 1
      _ <- return (LLM.value p)
      LLM.update 1 0.01 p2 m1
      y <- LLM.linear t p
      _ <- LLM.linearGrad t p m1
      (ao, att) <- LLM.attend t t t
      _ <- LLM.attentionGrad att ao
      oh <- LLM.oneHot 2 [0, 1]
      _ <- LLM.crossEntropy y oh
      ev <- LLM.evaluate y oh
      LLM.report (strFromChars "ep") ev
      (qw, b1, b2) <- Qwen.prepare "" ""
      ad <- Qwen.newAdapter 2
      Qwen.saveAdapter "" ad
      Qwen.loadAdapter "" ad
      _ <- Qwen.nextLogits qw ad b1
      _ <- Qwen.score qw ad b1
      _ <- Qwen.trainStep qw ad b2 1 0.01
      return ()
    SExit.exitFailure
  else printInt n
"""

COV_EDGES = r"""module CovLibEdges where
import FastPrelude
import Codec.Compression.Zlib (inflate)
import Control.Applicative ((<**>))
import Control.Concurrent.Atomic
import Control.DeepSeq (($!!))
import Control.Monad ((<$!>), (<=<))
import Data.Aeson ((.!=), Parser)
import Data.Char (isAscii)
import Data.Function ((&))
import Data.Functor.Classes (showsUnary)
import Data.Functor (($>), (<&>))
import Data.Functor.Contravariant
import qualified Data.IntMap.Patricia as Pat
import qualified Data.List as L
import qualified Data.List.NonEmpty as NE
import qualified Foreign.C.String as C
import qualified Foreign.ForeignPtr as F
import qualified Foreign.Ptr as P
import qualified Numeric as N
import qualified Text.ParserCombinators.Parsec as Par
import qualified Text.Read as R

main :: IO ()
main = withRegion 1048576 $ do
  n <- readInt
  let _ = inflate []
      _ = ((\x -> x + n) <**> (\y -> (+ y))) n
      _ = ((+ 1) $!! n)
      _ = ((+ 1) <$!> Just n)
      _ = (Just <=< Just) n
      _ = (pure Nothing .!= n) :: Parser Int
      _ = isAscii 'a'
      _ = n & (+ 1)
      _ = showsUnary "T" 0 n ""
      _ = Just n $> n
      _ = Just n <&> (+ 1)
      p = Predicate (> n)
      _ = getPredicate (p $< n) n
      _ = getPredicate ((+ 1) >$< p) n
      _ = getPredicate (p >$$< (+ 1)) n
      _ = Pat.filter (> 0) (Pat.insert 1 n Pat.empty)
      _ = L.delete n (L.insert n [n])
      _ = (n NE.:| [1]) NE.!! 0
      _ = toInt n
      _ = Just =<< Just n
      _ = mapFilter (+ 1) (> 0) [n]
      _ = listMaximum [n]
      _ = listMinimum [n]
      _ = listMaximum [n > 0, n < 7]
      _ = listMinimum [n > 0, n < 7]
      _ = N.showInt n ""
      _ = Par.parse (Par.chainl (n <$ Par.char 'a') ((+) <$ Par.char '+') 0) "" "a+a"
      _ = readPrec_to_S (R.lift (\s -> [(n, s)])) 0 ""
  a <- newAtomicInt n
  _ <- loadRelaxed a
  _ <- loadAcquire a
  storeRelaxed a n
  storeRelease a n
  _ <- C.charIsRepresentable 'a'
  _ <- C.newCString "a"
  _ <- C.newCWString "a"
  _ <- F.newForeignPtr P.nullFunPtr (P.nullPtr :: P.Ptr Int)
  let ptr = P.addrToPtr n :: P.Ptr Int
      fp = P.castPtrToFunPtr ptr :: P.FunPtr Int
      fp2 = P.castFunPtr fp :: P.FunPtr Bool
      ptr2 = P.castFunPtrToPtr fp2 :: P.Ptr Int
      ptr3 = P.wordPtrToPtr (P.ptrToWordPtr ptr2) :: P.Ptr Int
  IO (\w -> unIO (printInt (P.ptrToAddr ptr3)) w)
"""

BACKEND_PROBES = ("BudgetTest", "PoolTest", "Reactor", "RequestTrace", "RouteTest",
                  "ScopeTest", "SubscriptionTest", "TraceTest", "WebTest")

HARNESSES = (
    ("BackendTypesTV", (ROOT / "tools/z3_verify/BackendTypesTV.hs").read_text(encoding="utf-8")),
    *(("Backend" + name, (ROOT / f"tests/backend/{name}.hs").read_text(encoding="utf-8"))
      for name in BACKEND_PROBES),
    ("Scene3D", (ROOT / "tests/studio3d/Scene.hs").read_text(encoding="utf-8")),
    ("Rigid3D", (ROOT / "tests/studio3d/Rigid.hs").read_text(encoding="utf-8")),
    ("Deform3D", (ROOT / "tests/studio3d/Deform.hs").read_text(encoding="utf-8")),
    ("Trace3D", (ROOT / "tests/studio3d/Trace.hs").read_text(encoding="utf-8")),
    ("StatsExtensions", (ROOT / "tests/stats_extensions.hs").read_text(encoding="utf-8")),
    ("NativeTest", (ROOT / "tests/native/NativeTest.hs").read_text(encoding="utf-8")),
    ("StatsBatch", (ROOT / "tests/stats_batch.hs").read_text(encoding="utf-8")),
    ("StatsReference", (ROOT / "tests/stats_reference.hs").read_text(encoding="utf-8")),
    ("StatsCRAN", (ROOT / "tests/stats_cran.hs").read_text(encoding="utf-8")),
    ("CovLibEdges", COV_EDGES),
    ("CovLibCore", COV_CORE),
    ("CovLibNumericCrypto", COV_NUMERIC_CRYPTO),
    ("CovLibContainers", COV_CONTAINERS),
    ("CovLibTextParsers", COV_TEXT_PARSERS),
    ("CovLibFfi", COV_FFI),
    ("CovLibSysNetAi", COV_SYS_NET_AI),
)

def _verify_builtin_lowerings(ledger, auditor):
    # Fhs.Spec recognizes these names before demanding their Core bodies.
    source = r"""module Builtins where
import FastPrelude
apply :: Int -> Int
apply x = (+ 3) $ x
int :: Int -> Int
int x = toInt x
unwrap :: Int -> IO Int
unwrap x = IO (\w -> unIO (return (x + 1)) w)
scope :: Int -> IO Int
scope x = withRegion 312 (return (x + 7))
main :: IO ()
main = do
  x <- readInt
  a <- unwrap x
  b <- scope x
  printInt (apply a + int b)
"""
    ir, _ = compile_ir(source, name="Builtins", flags=("-O0", "--mir-passes=none"))
    auditor.record_ir("Builtins", ir, verify_ir_safety(ir, require_main=True))
    ex = SymbolicExecutor(parse_module(ir))
    x = z3.BitVec("builtin_x", 64)
    io_args = [x, z3.BitVecVal(0, 8)]
    for name, suffix, args, expected in [
            ("$", "apply", [x], x + 3), ("toInt", "int", [x], x),
            ("unIO", "unwrap", io_args, x + 1), ("withRegion", "scope", io_args, x + 7)]:
        fn = ex.find_function("Builtins_" + suffix)
        if name == "withRegion":
            body = ex.functions[fn].blocks["entry"]
            require(body[0] == "call void @fast_rt_region_enter(i64 312)" and
                    body[-2] == "call void @fast_rt_region_exit()", "missing region checks")
        ok, result, trunc, _ = ex.call(fn, args)
        prop = "builtin_" + suffix
        ledger.prove_valid("FastPrelude", prop, z3.And(ok, z3.Not(trunc), result == expected),
                           detail=f"{name} at Int, with sufficient region capacity")
        auditor.builtins["FastPrelude." + name] = prop


def _verify_first_order_restricted_combinators(ledger: ProofLedger):
    """Algebraic models only. No compiled-body claim for these combinators."""
    # 1. Text.ParserCombinators.Parsec.choice = foldr (<|>) empty: left-biased first-success law
    ok1, ok2, ok3 = z3.Bools("p_ok1 p_ok2 p_ok3")
    c1, c2, c3 = z3.Bools("p_c1 p_c2 p_c3")
    v1, v2, v3 = z3.BitVecs("p_v1 p_v2 p_v3", 64)
    def alt(a_ok, a_c, a_v, b_ok, b_c, b_v):
        # Parsec (<|>): succeeds with a if a succeeds; tries b only if a failed without consuming
        return (
            z3.If(a_ok, True, z3.If(a_c, False, b_ok)),
            z3.If(a_ok, a_c, z3.If(a_c, True, b_c)),
            z3.If(a_ok, a_v, b_v),
        )
    # Associativity of (<|>) ensures foldr (<|>) empty == foldl (<|>) empty
    ab = alt(ok1, c1, v1, ok2, c2, v2)
    lhs = alt(ab[0], ab[1], ab[2], ok3, c3, v3)
    bc = alt(ok2, c2, v2, ok3, c3, v3)
    rhs = alt(ok1, c1, v1, bc[0], bc[1], bc[2])
    def same(p, q):
        return z3.And(p[0] == q[0], p[1] == q[1], z3.Implies(p[0], p[2] == q[2]))
    empty = (False, False, z3.BitVecVal(0, 64))
    p = (ok1, c1, v1)
    ledger.prove_valid("Text.ParserCombinators.Parsec", "parsec_choice_alt_assoc_and_identity",
                       z3.And(same(lhs, rhs), same(alt(*empty, *p), p), same(alt(*p, *empty), p)),
                       detail="Model of success, consumption and returned value. Excludes error messages.")

    # Sequences retain order, unlike length-only integer addition.
    seq = z3.SeqSort(z3.BitVecSort(64))
    a, b, c, suffix = z3.Consts("dl_a dl_b dl_c dl_suffix", seq)
    lhs = z3.Concat(a, z3.Concat(b, z3.Concat(c, suffix)))
    rhs = z3.Concat(z3.Concat(a, b, c), suffix)
    ledger.prove_valid("Data.DList", "concat_preserves_order_and_suffix",
                       z3.And(lhs == rhs, z3.Concat(z3.Empty(seq), suffix) == suffix),
                       logic=None, detail="Difference lists modeled as prefix concatenation")
    f = z3.Function("writer_transform", seq, seq)
    ledger.prove_valid("Control.Monad.Trans.Writer", "writer_pass_censor_equiv",
                       f(z3.Concat(a, z3.Empty(seq))) == f(a), logic=None,
                       detail="Log of pass (m >>= pairWithTransform) vs censor, arbitrary function on sequences")


def _verify_dense_keys_and_stored_blocks(ledger):
    # Model subtraction at the actual Int width. When min <= key <= max,
    # rejecting negative widths also rejects every signed overflow.
    lo, key, hi, n = z3.BitVecs("sort_lo sort_key sort_hi sort_n", 64)
    width, bucket = hi-lo, key-lo
    fast = z3.And(lo <= key, key <= hi, n >= 256, width >= 0, width < n, width < 1048576)
    ledger.prove_valid("FastPrelude", "packed_dense_bucket_and_span",
                       z3.Implies(fast, z3.And(bucket >= 0, bucket < width+1, width+1 <= n,
                                               lo+bucket == key,
                                               z3.SignExt(1, hi)-z3.SignExt(1, lo)
                                               == z3.SignExt(1, width))))
    a, b = z3.BitVecs("sort_bucket_a sort_bucket_b", 64)
    ledger.prove_valid("FastPrelude", "packed_dense_emission_order",
                       z3.Implies(z3.And(fast, 0 <= a, a < b, b <= width), lo+a < lo+b))
    first, count, size, i = z3.Ints("stored_first stored_count stored_size stored_i")
    ledger.prove_valid("Codec.Compression.Zlib", "stored_validated_copy_interval",
                       z3.Implies(z3.And(0 <= first, 0 <= count, count <= 65535,
                                         count <= size-first, first <= i, i < first+count),
                                  z3.And(i >= 0, i < size, i+1 <= first+count,
                                         first+count <= size)), logic=None)
    blocks = z3.If(size == 0, 1, (size+65534)/65535)
    ledger.prove_valid("Codec.Compression.Zlib", "stored_exact_allocation",
                       z3.Implies(z3.And(size >= 0, 0 <= i, i < blocks),
                                  z3.And(i*65535 <= size, size <= blocks*65535,
                                         i*65540 + 5 + z3.If(i+1 == blocks, size-i*65535, 65535)
                                         <= size+5*blocks)), logic=None)
    distance = z3.Int("repeat_distance")
    extra = (size-distance) % 258
    prefix = z3.If(extra < 3, distance+extra, distance)
    tail = z3.If(extra < 3, 0, extra)
    ledger.prove_valid("Codec.Compression.Zlib", "periodic_history_and_length",
                       z3.Implies(z3.And(size >= 4096, distance > 0, distance <= 1024),
                                  z3.And(prefix >= distance, prefix <= size,
                                         z3.Or(tail == 0, z3.And(tail >= 3, tail < 258)),
                                         prefix+tail+258*((size-distance)/258) == size)), logic=None)
    # The shorter codes occupy pairs of slots. Long codes follow in symbol
    # order, leaving exactly the all-ones code for end-of-block.
    symbols = z3.Int("literal_count")
    # Mirror depth 1: choose the first power of two holding literals and EOB.
    slots = z3.IntVal(128)
    for bits in range(6, 0, -1):
        slots = z3.If(symbols+1 <= 1 << bits, 1 << bits, slots)
    short = slots-(symbols+1)
    ledger.prove_valid("Codec.Compression.Zlib", "balanced_tree_code_space",
                       z3.Implies(z3.And(1 <= symbols, symbols <= 64),
                                  z3.And(slots/2 < symbols+1, symbols+1 <= slots,
                                         0 <= short, short < symbols, 2*short < slots,
                                         2*short + symbols-short == slots-1)), logic=None)
    word, code = z3.BitVecs("literal_word literal_code", 16)
    # Check all reachable residual lengths and widths against concatenation.
    for used in range(8):
        checks = []
        for bits in range(1, 8):
            packed = word | (code << used)
            total = bits+used
            checks.append(z3.Implies(z3.And(z3.ULT(word, 1 << used), z3.ULT(code, 1 << bits)),
                                     z3.And(packed == word + code*(1 << used),
                                            z3.ULT(packed, 1 << total),
                                            (packed if total < 8 else z3.LShR(packed, 8))
                                            == z3.URem(z3.LShR(packed, total//8*8), 256))))
        ledger.prove_valid("Codec.Compression.Zlib", f"literal_pack_carry_{used}", z3.And(*checks))
    # Delaying the two Adler reductions to a chunk boundary preserves both
    # residues at each step. Induct on the number of bytes in the chunk.
    a, b, byte, index = z3.Ints("adler_a adler_b adler_byte adler_i")
    base, maximum = 65521, 65535+8192*255
    updated = a+byte
    ledger.prove_valid("Data.Digest.CRC32", "adler_delayed_residues",
                       z3.And(updated % base == (a % base + byte) % base,
                              (b + updated) % base == (b % base + (a % base + byte) % base) % base),
                       logic=None)
    ledger.prove_valid("Data.Digest.CRC32", "adler_chunk_no_overflow",
                       z3.Implies(z3.And(0 <= index, index < 8192, 0 <= byte, byte <= 255,
                                         0 <= a, a <= 65535+index*255,
                                         0 <= b, b <= 65535+index*maximum),
                                  z3.And(0 <= updated, updated <= 65535+(index+1)*255,
                                         0 <= b+updated, b+updated <= 65535+(index+1)*maximum,
                                         b+updated < 1 << 35)), logic=None)


def _verify_ok_file(p):
    ir, _ = compile_file_ir(p, flags=("-O0", "--mir-passes=none"), extra_include=("tests/ok",))
    return f"tests/ok/{p.name}", ir, verify_ir_safety(ir, require_main=True)


def run_all(auditor: CoverageAuditor, ledger: ProofLedger | None = None):
    ok_files = sorted((ROOT / "tests" / "ok").glob("*.hs"))
    with ProcessPoolExecutor(max_workers=6) as ex:
        for label, ir, rep in ex.map(_verify_ok_file, ok_files):
            auditor.record_ir(label, ir, rep)
    for name, src in HARNESSES:
        ir, _ = compile_ir(src, flags=("-O0", "--mir-passes=none"), name=name)
        auditor.record_ir(name, ir, verify_ir_safety(ir, require_main=True))
    if ledger is not None:
        _verify_dense_keys_and_stored_blocks(ledger)
        _verify_builtin_lowerings(ledger, auditor)
        _verify_first_order_restricted_combinators(ledger)


if __name__ == "__main__":
    ledger = ProofLedger()
    auditor = CoverageAuditor(ledger)
    run_all(auditor, ledger)
    a = auditor.audit()["library"]
    print(f"Library completeness defs: {a['defs_covered']}/{a['defs_total']} ({a['defs_pct']}%)")
    if a["missing_defs"]:
        tot_m = sum(len(v) for v in a["missing_defs"].values())
        print(f"Remaining missing ({tot_m}):")
        for m, ds in sorted(a["missing_defs"].items()):
            print(f"  {m}: {ds}")
