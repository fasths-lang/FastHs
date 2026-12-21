-- Qwen3.5-2B text backbone. Cache the final token of each prompt once.
-- Only the final MLP down_proj has a trainable low-rank update.
module AI.Qwen
  ( Qwen, Batch, Adapter, prepare, newAdapter, saveAdapter, loadAdapter
  , score, trainStep, nextLogits
  ) where

import FastPrelude
import AI.LLM
import Control.KUDA
import Foreign.C.String (CString, withCString)

data Qwen = Qwen Tensor Tensor

data Batch = Batch Tensor Tensor Tensor

data Adapter = Adapter Parameter Parameter

foreign import ccall "kh_qwen_prepare" extract :: CString -> CString -> IO ()
foreign import ccall "kh_qwen_result" result :: Int -> IO Tensor

prepare :: FilePath -> FilePath -> IO (Qwen, Batch, Batch)
prepare weights plan = do
  withCString weights $ \w -> withCString plan (extract w)
  embed <- result 0
  gamma <- result 1
  features <- result 2
  residual <- result 3
  targets <- result 4
  testX <- result 5
  testH <- result 6
  testY <- result 7
  return (Qwen embed gamma, Batch features residual targets, Batch testX testH testY)

-- alpha = rank. The initial update A B is exactly zero.
newAdapter :: Int -> IO Adapter
newAdapter rank = do
  a <- uniform 6144 rank 42 (1.0 / sqrt 6144.0)
  b <- zeros rank 2048
  pa <- parameter a
  pb <- parameter b
  return (Adapter pa pb)

saveAdapter :: FilePath -> Adapter -> IO ()
saveAdapter path (Adapter a b) = saveWeights path [value a, value b]

loadAdapter :: FilePath -> Adapter -> IO ()
loadAdapter path (Adapter a b) = loadWeights path [value a, value b]

forward :: Qwen -> Adapter -> Batch -> IO (Tensor, Tensor, Tensor)
forward (Qwen embed gamma) (Adapter a b) (Batch x h _) = do
  z <- matmul x (value a)
  delta <- matmul z (value b)
  post <- add h delta
  hidden <- rmsNorm post gamma
  logits <- matmulT hidden embed
  return (logits, post, z)

-- One full-vocabulary row for the next token of each cached prompt.
nextLogits :: Qwen -> Adapter -> Batch -> IO Tensor
nextLogits model adapter batch = do
  (logits, _, _) <- forward model adapter batch
  return logits

score :: Qwen -> Adapter -> Batch -> IO (Float, Int, [Int])
score model adapter batch@(Batch _ _ targets) = withFrame $ do
  logits <- nextLogits model adapter batch
  evaluate logits targets

trainStep :: Qwen -> Adapter -> Batch -> Int -> Float -> IO Float
trainStep model@(Qwen embed gamma) adapter@(Adapter a b) batch@(Batch x _ targets) step lr =
  withFrame $ do
    (logits, post, z) <- forward model adapter batch
    (loss, dy) <- crossEntropy logits targets
    dh <- matmul dy embed
    grad <- rmsBackward post gamma dh
    db <- matmulLeftT z grad
    dz <- matmulT grad (value b)
    da <- matmulLeftT x dz
    update step lr a da
    update step lr b db
    return loss
