-- Synchronous host transfers and ordered device operations. Build once
-- with make kuda. The compiler links the archive when withKUDA is used.
module Control.KUDA
  ( Tensor, withKUDA, withFrame, usingGPU, deviceName, synchronize
  , saveWeights, loadWeights, trimCache
  , zeros, uniform, upload, download, copyIn, copyOut, rows, cols, zerosLike
  , matmul, matmulT, matmulLeftT, matmulInto, matmulBatchInto, add, multiply
  , matmulBiasReluBatchInto
  , softmax, rmsNorm, siluMul, sigmoidMul, causalMask
  , rmsBackward, softmaxBackward, siluBackward, metrics, crossEntropyGrad, adam
  ) where

import FastPrelude
import Foreign.C.String (CString, peekCString, withCString)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (withArrayLen, allocaArray, peekArray)
import Foreign.Ptr (Ptr)

-- Expired IDs fail validation, even when a device slot has been reused.
newtype Tensor = Tensor Int

foreign import ccall "fast_kuda_begin" begin :: IO ()
foreign import ccall "kh_end" finish :: IO ()
foreign import ccall "kh_mark" mark :: IO Int
foreign import ccall "kh_rewind" rewind :: Int -> IO ()
foreign import ccall "kh_gpu" gpu :: IO Int
foreign import ccall "kh_name" name :: CString -> IO ()
foreign import ccall "kh_sync" synchronize :: IO ()

withKUDA :: IO a -> IO a
withKUDA action = do
  begin
  result <- action
  finish
  return result

-- Temporaries become invalid on return. Previously allocated parameters
-- and Adam moments stay live. Slots are recycled in default-stream order.
withFrame :: IO a -> IO a
withFrame action = do
  top <- mark
  result <- action
  rewind top
  return result

usingGPU :: IO Bool
usingGPU = do
  flag <- gpu
  return (flag /= 0)

deviceName :: IO String
deviceName = allocaBytes 128 $ \buf -> do
  name buf
  peekCString buf

foreign import ccall "kh_rows" rows :: Tensor -> IO Int
foreign import ccall "kh_cols" cols :: Tensor -> IO Int
foreign import ccall "kh_alloc" zeros :: Int -> Int -> IO Tensor
foreign import ccall "kh_uniform" uniform :: Int -> Int -> Int -> Float -> IO Tensor
foreign import ccall "kh_upload" copyIn :: Tensor -> Ptr Float -> Int -> IO ()
foreign import ccall "kh_download" copyOut :: Tensor -> Ptr Float -> Int -> IO ()

zerosLike :: Tensor -> IO Tensor
zerosLike t = do
  m <- rows t
  n <- cols t
  zeros m n

upload :: Int -> Int -> [Float] -> IO Tensor
upload m n xs = do
  t <- zeros m n
  withArrayLen xs (\len p -> copyIn t p len)
  return t

download :: Tensor -> IO [Float]
download t = do
  m <- rows t
  n <- cols t
  allocaArray (m * n) $ \p -> do
    copyOut t p (m * n)
    peekArray (m * n) p

foreign import ccall "kh_mm" mm :: Tensor -> Tensor -> Int -> Tensor -> IO Tensor
foreign import ccall "kh_binary" binary :: Int -> Tensor -> Tensor -> IO Tensor
foreign import ccall "kh_rms" rms :: Tensor -> Tensor -> Tensor -> IO Tensor

matmul :: Tensor -> Tensor -> IO Tensor
matmul a b = mm a b 0 (Tensor 0)

-- A B^T, for linear projections and query/key products.
matmulT :: Tensor -> Tensor -> IO Tensor
matmulT a b = mm a b 2 (Tensor 0)

-- A^T B, for weight gradients.
matmulLeftT :: Tensor -> Tensor -> IO Tensor
matmulLeftT a b = mm a b 1 (Tensor 0)

matmulInto :: Tensor -> Tensor -> Tensor -> IO ()
matmulInto a b c = do
  _ <- mm a b 0 c
  return ()

-- Independent row-major products, stacked vertically. For batch size b
-- in [1,65535], supply (b*m,k), (b*k,n), (b*m,n) FP32 tensors. As with
-- matmulInto, the destination must be distinct and submission is ordered.
foreign import ccall "kh_mm_batch" matmulBatchInto :: Int -> Tensor -> Tensor -> Tensor -> IO ()

-- Batched A*B, a shared 1-by-n bias and ReLU in a single submission.
-- The last tensor is the destination and must not alias any input.
foreign import ccall "kh_mm_bias_relu" matmulBiasReluBatchInto :: Int -> Tensor -> Tensor -> Tensor -> Tensor -> IO ()

add :: Tensor -> Tensor -> IO Tensor
add = binary 0

multiply :: Tensor -> Tensor -> IO Tensor
multiply = binary 1

siluMul :: Tensor -> Tensor -> IO Tensor
siluMul = binary 2

sigmoidMul :: Tensor -> Tensor -> IO Tensor
sigmoidMul = binary 3

rmsNorm :: Tensor -> Tensor -> IO Tensor
rmsNorm x gamma = rms x gamma (Tensor 0)

rmsBackward :: Tensor -> Tensor -> Tensor -> IO Tensor
rmsBackward = rms

foreign import ccall "kh_softmax" softmax :: Tensor -> IO Tensor
foreign import ccall "kh_mask" causalMask :: Tensor -> Float -> IO ()
foreign import ccall "kh_softmax_back" softmaxBackward :: Tensor -> Tensor -> Float -> IO Tensor
foreign import ccall "kh_silu_back" siluBack :: Tensor -> Tensor -> Tensor -> Tensor -> Tensor -> IO ()
foreign import ccall "kh_metrics" metrics :: Tensor -> Tensor -> IO Tensor
foreign import ccall "kh_ce_back" crossEntropyGrad :: Tensor -> Tensor -> IO Tensor
foreign import ccall "kh_adam" adam :: Tensor -> Tensor -> Tensor -> Tensor -> Int -> Float -> IO ()

siluBackward :: Tensor -> Tensor -> Tensor -> IO (Tensor, Tensor)
siluBackward g u dy = do
  dg <- zerosLike g
  du <- zerosLike u
  siluBack g u dy dg du
  return (dg, du)

foreign import ccall "kh_trim" trimCache :: IO ()
foreign import ccall "kh_checkpoint" checkpoint :: CString -> Ptr Int -> Int -> Int -> IO ()

weightFile :: Int -> FilePath -> [Tensor] -> IO ()
weightFile mode path ts =
  withCString path $ \p ->
    withArrayLen (map (\(Tensor i) -> i) ts) $ \n ids -> checkpoint p ids n mode

saveWeights :: FilePath -> [Tensor] -> IO ()
saveWeights = weightFile 0

loadWeights :: FilePath -> [Tensor] -> IO ()
loadWeights = weightFile 1
