module TestKUDA where

import AI.LLM
import Control.Concurrent
import Control.KUDA

emit :: Str -> Tensor -> IO ()
emit key t = do
  xs <- download t
  putStrLn (strConcat [key, " ", strFromChars (show xs)])

tile :: FilePath -> Int -> Int -> Int -> IO ()
tile path m n k = withFrame $ do
  a <- uniform m k 123 1.0
  b <- uniform k n 456 1.0
  c <- zeros m n
  matmulInto a b c
  saveWeights path [a, b, c]

batchTile :: FilePath -> Int -> Int -> Int -> Int -> IO ()
batchTile path count m n k = withFrame $ do
  a <- uniform (count*m) k 789 1.0
  b <- uniform (count*k) n 987 1.0
  c <- zeros (count*m) n
  matmulBatchInto count a b c
  saveWeights path [a, b, c]

fusedTile :: FilePath -> Int -> Int -> Int -> Int -> IO ()
fusedTile path count m n k = withFrame $ do
  a <- uniform (count*m) k 429 1.0
  b <- uniform (count*k) n 111 1.0
  bias <- uniform 1 n 871 1.0
  c <- zeros (count*m) n
  matmulBiasReluBatchInto count a b bias c
  saveWeights path [a, b, c, bias]

checks :: IO ()
checks = do
  g <- usingGPU
  putStrLn (if g then "cuda" else "cpu")
  a <- upload 2 3 [1, 2, 3, 4, 5, 6]
  b <- upload 3 2 [2, 3, 4, 5, 6, 7]
  matmul a b >>= emit "ab"
  matmulT a a >>= emit "aat"
  matmulLeftT a a >>= emit "ata"
  multiply a a >>= emit "square"
  add a a >>= emit "double"
  sigmoidMul a a >>= emit "sigmoid"
  x <- upload 2 2 [0.7, -1.2, 0.5, 0.9]
  u <- upload 2 2 [1.3, -0.4, -0.1, 0.3]
  v <- upload 2 2 [-0.8, 0.5, 0.7, 1.1]
  dy <- upload 2 2 [1.1, 0.4, -0.5, 0.3]
  gamma <- upload 1 2 [1.1, 0.7]
  rmsNorm x gamma >>= emit "rms"
  rmsBackward x gamma dy >>= emit "drms"
  (dg, du) <- siluBackward x u dy
  siluMul x u >>= emit "silu"
  emit "dg" dg
  emit "du" du
  (out, tape) <- attend x u v
  emit "attention" out
  (dq, dk, dv) <- attentionGrad tape dy
  emit "dq" dq
  emit "dk" dk
  emit "dv" dv
  targets <- upload 2 1 [1, 0]
  (loss, grad) <- crossEntropy x targets
  putStrLn (strAppend "loss " (showFloat loss))
  emit "grad" grad
  p <- parameter x
  update 1 0.01 p grad
  emit "adam" (value p)
  extreme <- upload 2 2 [1000, -1000, 0, 0]
  metrics extreme targets >>= emit "extreme"
  -- Both facilities can submit work from the owner, in either order.
  let z = sum (parGenerate 2 99 (\i -> i))
  when (z /= 4851) (panic "CPU reduction failed")
  large <- uniform 129 129 10 1.0
  out2 <- matmul large large
  synchronize
  saveWeights "build/kuda-test.fhk" [out2, a]
  dest <- zerosLike out2
  a2 <- zerosLike a
  loadWeights "build/kuda-test.fhk" [dest, a2]
  emit "restore" a2
  tile "build/kuda-workers.fhk" 128 128 128
  tile "build/kuda-wide.fhk" 256 320 80
  tile "build/kuda-depth.fhk" 256 320 81
  tile "build/kuda-edge.fhk" 257 319 64
  tile "build/kuda-large.fhk" 1024 1152 64
  batchTile "build/kuda-batch.fhk" 7 17 31 19
  batchTile "build/kuda-fifteen.fhk" 15 64 64 64
  batchTile "build/kuda-sixteen.fhk" 16 64 64 64
  batchTile "build/kuda-stacked.fhk" 2 320 256 64
  batchTile "build/kuda-last.fhk" 65535 1 1 1
  batchTile "build/kuda-micro.fhk" 37 3 5 31
  fusedTile "build/kuda-bias-tail.fhk" 3 3 5 17
  fusedTile "build/kuda-bias-limit.fhk" 19 8 8 128
  fusedTile "build/kuda-bias-over.fhk" 2 8 8 129
  fusedTile "build/kuda-bias-non.fhk" 3 5 13 19
  fusedTile "build/kuda-bias-edge.fhk" 2 17 31 23
  fusedTile "build/kuda-bias-panel.fhk" 16 64 64 64
  fusedTile "build/kuda-bias-wide.fhk" 1 1024 1024 64
  destSmall <- zeros 2 2
  matmulBatchInto 1 a b destSmall
  emit "singleton" destSmall
  trimCache

failure :: Str -> IO ()
failure key = do
  a <- zeros 2 2
  if key == "expired" then do
    dead <- withFrame (zeros 2 2)
    _ <- zeros 2 2
    emit "stale" dead
  else if key == "shape" then do
    b <- zeros 1 3
    matmul a b >>= emit "bad"
  else if key == "labels" then do
    labels <- upload 2 1 [0, 2]
    evaluate a labels >>= report "bad"
  else if key == "alias" then matmulInto a a a
  else if key == "bias-alias" then do
    v <- zeros 1 2
    t <- zeros 1 2
    matmulBiasReluBatchInto 1 t a v v
  else if key == "bias-shape" then do
    t <- zeros 2 2
    matmulBiasReluBatchInto 1 a a a t
  else if key == "batch-zero" then matmulBatchInto 0 a a a
  else if key == "batch-limit" then matmulBatchInto 65536 a a a
  else if key == "batch-alias" then matmulBatchInto 1 a a a
  else if key == "batch-shape" then matmulBatchInto 2 a a a
  else if key == "batch-rows" then do
    t <- zeros 3 1
    matmulBatchInto 2 t a a
  else if key == "batch-output" then do
    t <- zeros 2 1
    matmulBatchInto 1 a a t
  else if key == "upload" then upload 1 2 [1] >>= emit "bad"
  else if key == "checkpoint" then loadWeights "build/kuda-test.fhk" [a]
  else zeros 999999999999 999999999999 >>= emit "bad"

main :: IO ()
main = withRegion (8 * 1024 * 1024) $ do
  args <- getArgs
  case args of
    [] -> withKUDA checks
    [key] -> withKUDA (failure key)
    _ -> panic "unexpected arguments"
