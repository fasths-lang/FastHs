module Main where
import Data.Sized
import qualified Data.Sized as V
import qualified Data.Matrix as Raw
import qualified Data.Matrix.Sized as M
import qualified Numeric.Sparse.Sized as S
import qualified Data.Media.Sized as B

dense :: IO ()
dense = do
  case (M.generate 2 3 (\i j -> 2.0), M.generate 3 1 (\i j -> 3.0)) of
    (Just a,Just b) ->
      case M.tryMul a b of
        Just c -> do
          printInt (if M.at c (fin 2 1) (fin 1 0) == 18.0 then 18 else -1)
          case M.withShape (M.forget c) of
            Pack m (Pack n d) -> printInt (sizeInt m * 10 + Raw.columns (M.forget d))
        Nothing -> printInt (-1)
    _ -> printInt (-1)
  case (M.generate 9223372036854775807 0 (\_ _ -> 0.0), M.generate 0 2 (\_ _ -> 0.0)) of
    (Just a,Just b) ->
      case M.tryMul a b of
        Nothing -> printInt 9
        Just _ -> printInt (-1)
    _ -> printInt (-1)
  case M.generate 1152921504606846976 1 (\_ _ -> 0.0) of
    Nothing -> printInt 8
    Just _ -> printInt (-1)

sparse :: IO ()
sparse = do
  let offsets = tabulate 3 finInt
      indices = tabulate 2 finInt
      weights = V.replicate 2 3.0
  case S.fromCSR 2 2 offsets indices weights of
    Just a ->
      case S.spmv a (V.replicate 2 2.0) of
        Just x -> printInt (if first x == 6.0 then sizeInt (S.rows a) else -1)
        Nothing -> printInt (-1)
    Nothing -> printInt (-1)
  case S.fromCSR 2 2 offsets (V.replicate 2 2) weights of
    Just _ -> printInt (-1)
    Nothing -> printInt 11
  case S.fromCSR 2 2 (V.replicate 3 0) indices weights of
    Just _ -> printInt (-1)
    Nothing -> printInt 12

media :: IO ()
media = do
  case B.rgba 1 "ABCD" of
    Nothing -> printInt (-1)
    Just p -> case B.over p p of
      Just q -> printInt (strLen (B.rgbaBytes q))
      Nothing -> printInt (-1)
  case B.pcm16 1 "ab" of
    Nothing -> printInt (-1)
    Just p -> case B.mix p p of
      Just q -> printInt (strLen (B.pcmBytes q))
      Nothing -> printInt (-1)
  case (B.rgba 4611686018427387904 "", B.pcm16 1 "a") of
    (Nothing, Nothing) -> printInt 13
    _ -> printInt (-1)

main :: IO ()
main = withRegion 2097152 $ do
  dense
  sparse
  media
