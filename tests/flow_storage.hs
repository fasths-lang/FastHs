module Main where

import qualified Data.Media.Buffer as B
import qualified Data.Matrix as M
import qualified Numeric.Sparse as S
import qualified Numeric.Schur as H
import qualified Data.Vector as V

mix :: B.Buffer -> B.Source -> B.Source -> Int -> Effect [State] ()
mix dst x y left =
  if left <= 0 then return ()
  else do
    ok <- B.mixPCM16 dst x y
    if ok then mix dst x y (left-1) else panic "mix"

main :: IO ()
main = withRegion 4194304 $ do
  mode <- readInt
  k <- readInt
  if mode == 0 then do
    let grow i s = if i == 0 then s else grow (i-1) (strAppend s s)
        payload = grow 16 (strFromChars [chr 1])
    dst <- B.new (strLen payload)
    mix dst (B.Current dst) (B.Bytes payload) k
    B.readByte dst 65535 >>= printInt
  else if mode == 1 then do
    let n = 256
        p = V.toList (V.generate (n+1) id)
        q = V.toList (V.generate n id)
        v = V.toList (V.generate n (\i -> if k == 1 then 1 else 1 + fromIntegral (rem i 32)))
        b = V.toList (V.replicate n 1)
    case S.fromCSR n n p q v of
      Nothing -> panic "CSR"
      Just a -> case S.conjugateGradient a b 1.0e-10 128 of
        Nothing -> panic "CG"
        Just x -> printDouble (last x)
  else do
    let a = M.generate 24 24 (\i j -> if k == 1 && i > j then 0 else fromIntegral (rem ((i+1)*(j+3)+i) 67))
    case H.realSchur a 1.0e-14 2000 of
      Just (q,t) -> printInt (M.rows q+M.columns t)
      Nothing -> panic "Schur"
