-- Small differentiable building blocks. All matrices are row-major.
-- Forward passes return explicit saved activations for backpropagation.
module AI.LLM
  ( Parameter, parameter, value, update, initWeight
  , linear, linearGrad, Attention, attend, attentionGrad
  , crossEntropy, evaluate, report, oneHot
  ) where

import FastPrelude
import Control.KUDA

data Parameter = Parameter Tensor Tensor Tensor

parameter :: Tensor -> IO Parameter
parameter w = do
  m <- zerosLike w
  v <- zerosLike w
  return (Parameter w m v)

initWeight :: Int -> Int -> Int -> IO Parameter
initWeight m n seed = do
  w <- uniform m n seed (sqrt (6.0 / fromIntegral (m + n)))
  parameter w

value :: Parameter -> Tensor
value (Parameter w _ _) = w

-- Call once per parameter after computing every gradient at the same step.
update :: Int -> Float -> Parameter -> Tensor -> IO ()
update step lr (Parameter w m v) g = adam w g m v step lr

data Attention = Attention Tensor Tensor Tensor Tensor Float

attend :: Tensor -> Tensor -> Tensor -> IO (Tensor, Attention)
attend q k v = do
  d <- cols q
  let scale = 1.0 / sqrt (fromIntegral d)
  s <- matmulT q k
  causalMask s scale
  p <- softmax s
  out <- matmul p v
  return (out, Attention q k v p scale)

attentionGrad :: Attention -> Tensor -> IO (Tensor, Tensor, Tensor)
attentionGrad (Attention q k v p scale) dy = do
  dv <- matmulLeftT p dy
  dp <- matmulT dy v
  ds <- softmaxBackward p dp scale
  dq <- matmul ds k
  dk <- matmulLeftT ds q
  return (dq, dk, dv)

-- Return the mean next-token loss, exact top-1 count and predictions.
evaluate :: Tensor -> Tensor -> IO (Float, Int, [Int])
evaluate logits targets = do
  scores <- metrics logits targets
  pairs <- download scores
  labels <- download targets
  let go (loss : best : rest) (y : ys) total hits acc =
        if isNaN loss || isInfinite loss then panic "non-finite loss or invalid target"
        else go rest ys (total + loss) (if best == y then hits + 1 else hits) (truncateFloat best : acc)
      go [] [] total hits acc = (total / fromIntegral (length acc), hits, reverse acc)
      go _ _ _ _ _ = panic "invalid metrics"
  return (go pairs labels 0 0 [])

crossEntropy :: Tensor -> Tensor -> IO (Float, Tensor)
crossEntropy logits targets = do
  (loss, _, _) <- evaluate logits targets
  grad <- crossEntropyGrad logits targets
  return (loss, grad)

report :: Str -> (Float, Int, [Int]) -> IO ()
report tag (loss, hits, preds) =
  putStrLn (strConcat [tag, " loss=", showFloat loss, " top1=", showInt hits, "/", showInt (length preds),
                       " ids=", strFromChars (show preds)])

-- For small alphabets only. Large vocabularies use indexed embeddings.
oneHot :: Int -> [Int] -> IO Tensor
oneHot vocab ids =
  let row i = if i < 0 || i >= vocab then panic "token out of range"
              else map (\j -> if i == j then 1.0 else 0.0) [0 .. vocab - 1]
  in upload (length ids) vocab (concatMap row ids)

linear :: Tensor -> Parameter -> IO Tensor
linear x w = matmul x (value w)

-- d(XW)/dX and d(XW)/dW applied to the incoming output gradient.
linearGrad :: Tensor -> Parameter -> Tensor -> IO (Tensor, Tensor)
linearGrad x w dy = do
  dx <- matmulT dy (value w)
  dw <- matmulLeftT x dy
  return (dx, dw)
