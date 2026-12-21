module Main where
import Data.Sized
import qualified Data.Sized as V
import qualified Data.Vector as RawV
import qualified Numeric.Sparse.Sized as S
import qualified Numeric.Sparse as RawS
import qualified Data.Media.Sized as B
import qualified Data.Media as RawB

pixelIds :: B.RGBA n -> Vec n Int
pixelIds p = tabulate (B.pixels p) finInt
sampleIds :: B.PCM16 n -> Vec n Int
sampleIds p = tabulate (B.samples p) finInt

media :: IO ()
media = do
  case (RawB.overRGBA "AAAA" "AAAAA", RawB.mixPCM16 "A" "A") of
    (Nothing, Nothing) -> printInt 11
    _ -> printInt (-1)
  case (B.rgba 1 "ABCD", B.rgba 1 "EFGH") of
    (Just p, Just q) -> case (B.over p q, RawB.overRGBA "ABCD" "EFGH") of
      (Just r, Just s) -> printInt (if strEq (B.rgbaBytes r) s then sizeInt (sizeOf (pixelIds r)) else -1)
      _ -> printInt (-1)
    _ -> printInt (-1)
  case (B.pcm16 2 "abcd", B.pcm16 2 "efgh") of
    (Just p, Just q) -> case (B.mix p q, RawB.mixPCM16 "abcd" "efgh") of
      (Just r, Just s) -> printInt (if strEq (B.pcmBytes r) s then sizeInt (sizeOf (sampleIds r)) else -1)
      _ -> printInt (-1)
    _ -> printInt (-1)

weights :: S.CSR m n z -> Vec n Double
weights a = V.replicate (S.columns a) 2.0

entries :: S.CSR m n z -> Vec z Int
entries a = tabulate (S.stored a) finInt

sparse :: IO ()
sparse = do
  case RawS.fromCSR 1 2 [0,1] [0] [3.0] of
    Just a -> case RawS.multiplyVector a (RawV.replicate 1 2.0) of
      Nothing -> printInt 12
      Just _ -> printInt (-1)
    Nothing -> printInt (-1)
  case S.fromCSR 2 3 (tabulate 3 finInt) (tabulate 2 finInt)
         (tabulate 2 (\i -> if finInt i == 0 then 0.0 else 3.0)) of
    Just a -> do
      printInt (sizeInt (sizeOf (entries a)))
      case S.spmv a (weights a) of
        Just x -> printInt (if index x (fin 2 1) == 6.0 then 6 else -1)
        Nothing -> printInt (-1)
      case S.transpose a of
        Just (Pack k t) -> do
          printInt (sizeInt (S.rows t) * 10 + sizeInt (S.columns t))
          printInt (sizeInt k)
          printInt (sizeInt (S.stored t))
          case S.spmv t (weights t) of
            Just x -> printInt (if index x (fin 3 1) == 6.0 then sizeInt (sizeOf x) else -1)
            Nothing -> printInt (-1)
        Nothing -> printInt (-1)
    Nothing -> printInt (-1)

-- Multiple entries in a column, an empty row, unsorted input by
-- destination, a signed zero and zero-sized dimensions.
scatter :: IO ()
scatter = do
  case RawS.fromCSR 4 3 [0,2,2,4,6] [0,2,0,1,0,2] [1.0,2.0,3.0,-0.0,5.0,6.0] of
    Just a -> case RawS.transpose a of
      Just t -> printInt (if RawS.toTriples t == [(0,0,1),(0,2,3),(0,3,5),(2,0,2),(2,3,6)] then 5 else -1)
      Nothing -> printInt (-1)
    Nothing -> printInt (-1)
  case S.fromCSR 0 2 (V.replicate 1 0) (tabulate 0 finInt) (V.replicate 0 0.0) of
    Just a -> case S.transpose a of
      Just (Pack z t) -> case S.transpose t of
        Just (Pack k u) -> printInt (sizeInt z + sizeInt k + sizeInt (S.rows u) + sizeInt (S.columns u))
        Nothing -> printInt (-1)
      Nothing -> printInt (-1)
    Nothing -> printInt (-1)
  case RawS.fromCSR 0 maxBound [0] [] [] of
    Just a -> case RawS.transpose a of
      Nothing -> printInt 13
      Just _ -> printInt (-1)
    Nothing -> printInt (-1)

main :: IO ()
main = withRegion 2097152 $ do
  media
  sparse
  scatter
