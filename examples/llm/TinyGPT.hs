module TinyGPT where

import AI.LLM
import Control.KUDA
import System.Time (getMonotonicMs)

-- Characters a..z, space and period. Each window predicts its next character.
vocab :: Int
vocab = 28

context :: Int
context = 32

width :: Int
width = 48

corpus :: String
corpus = "fasths learns to write. tiny models learn words. fasths runs on a gpu. tiny models run on a cpu. "

encode :: Char -> Int
encode c = if c == ' ' then 26 else if c == '.' then 27
           else if c >= 'a' && c <= 'z' then ord c - ord 'a'
           else panic "unknown character"

decode :: Int -> Char
decode i = if i == 26 then ' ' else if i == 27 then '.' else chr (i + ord 'a')

data Model = Model Parameter Parameter Parameter Parameter Parameter
  Parameter Parameter Parameter Parameter Parameter Tensor

initModel :: IO Model
initModel = do
  e <- initWeight vocab width 1
  pos <- initWeight context width 2
  q <- initWeight width width 3
  k <- initWeight width width 4
  v <- initWeight width width 5
  o <- initWeight width width 6
  gate <- initWeight width (2 * width) 7
  up <- initWeight width (2 * width) 8
  down <- initWeight (2 * width) width 9
  headW <- initWeight width vocab 10
  gamma <- upload 1 width (replicate width 1.0)
  return (Model e pos q k v o gate up down headW gamma)

weights :: Model -> [Tensor]
weights (Model e pos q k v o gate up down headW _) =
  map value [e, pos, q, k, v, o, gate, up, down, headW]

-- Save only the activations used by the reverse pass.
data Tape = Tape Tensor Tensor Attention Tensor Tensor Tensor Tensor Tensor Tensor Tensor Tensor

forward :: Model -> Tensor -> IO (Tensor, Tape)
forward (Model e pos wq wk wv wo gate up down headW gamma) tokens = do
  emb <- linear tokens e
  x <- add emb (value pos)
  a <- rmsNorm x gamma
  q <- linear a wq
  k <- linear a wk
  v <- linear a wv
  (mix, att) <- attend q k v
  proj <- linear mix wo
  h <- add x proj
  b <- rmsNorm h gamma
  g <- linear b gate
  u <- linear b up
  act <- siluMul g u
  mlp <- linear act down
  out <- add h mlp
  z <- rmsNorm out gamma
  logits <- linear z headW
  return (logits, Tape x a att mix h b g u act out z)

backward :: Model -> Tensor -> Tape -> Tensor -> Int -> IO ()
backward (Model e pos wq wk wv wo gate up down headW gamma) tokens (Tape x a att mix h b g u act out z) dy step = do
  (dz, dHead) <- linearGrad z headW dy
  dOut <- rmsBackward out gamma dz
  (dAct, dDown) <- linearGrad act down dOut
  (dg, du) <- siluBackward g u dAct
  (db1, dGate) <- linearGrad b gate dg
  (db2, dUp) <- linearGrad b up du
  db <- add db1 db2
  dh1 <- rmsBackward h gamma db
  dh <- add dOut dh1
  (dMix, dO) <- linearGrad mix wo dh
  (dq, dk, dv) <- attentionGrad att dMix
  (da1, dQ) <- linearGrad a wq dq
  (da2, dK) <- linearGrad a wk dk
  (da3, dV) <- linearGrad a wv dv
  tmp <- add da1 da2
  da <- add tmp da3
  dx1 <- rmsBackward x gamma da
  dx <- add dh dx1
  dE <- matmulLeftT tokens dx
  let apply = update step 0.003
  apply e dE
  apply pos dx
  apply wq dQ
  apply wk dK
  apply wv dV
  apply wo dO
  apply gate dGate
  apply up dUp
  apply down dDown
  apply headW dHead

-- The extra character supplies the label for the last position.
window :: Int -> IO (Tensor, Tensor)
window offset = do
  let ids = map encode (take (context + 1) (drop offset (corpus ++ corpus)))
  tokens <- oneHot vocab (take context ids)
  targets <- upload context 1 (map fromIntegral (tail ids))
  return (tokens, targets)

measure :: Model -> IO Float
measure model = withFrame $ do
  (tokens, targets) <- window 0
  (logits, _) <- forward model tokens
  (loss, _, _) <- evaluate logits targets
  return loss

-- Keep this small, repeating dataset resident. A real corpus should stream
-- batches. Only reporting steps need a host read of the loss.
train :: Model -> [(Tensor, Tensor)] -> Int -> IO ()
train model batches step =
  if step > 600 then return ()
  else do
    withRegion (2 * 1024 * 1024) $ withFrame $ do
      let (tokens, targets) = batches !! ((step * 37) `rem` length corpus)
      (logits, tape) <- forward model tokens
      grad <- crossEntropyGrad logits targets
      backward model tokens tape grad step
      when (step `rem` 150 == 0) $ do
        (loss, _, _) <- evaluate logits targets
        putStrLn (strConcat ["step=", showInt step, " loss=", showFloat loss])
    train model batches (step + 1)

-- Right padding cannot influence the chosen row because attention is causal.
next :: Model -> String -> IO Char
next model prefix = withFrame $ do
  let prompt = drop (max 0 (length prefix - context)) prefix
  tokens <- oneHot vocab (map encode (take context (prompt ++ replicate context ' ')))
  (logits, _) <- forward model tokens
  dummy <- zeros context 1
  (_, _, ids) <- evaluate logits dummy
  return (decode (ids !! (length prompt - 1)))

generate :: Model -> Int -> String -> IO String
generate model n prompt =
  if n <= 0 then return prompt
  else do
    c <- next model prompt
    generate model (n - 1) (prompt ++ [c])

main :: IO ()
main = withRegion (64 * 1024 * 1024) $ withKUDA $ do
  dev <- deviceName
  putStrLn dev
  model <- initModel
  batches <- mapM window [0 .. length corpus - 1]
  before <- measure model
  t0 <- getMonotonicMs
  train model batches 1
  synchronize
  t1 <- getMonotonicMs
  after <- measure model
  putStrLn (strConcat ["window_loss=", showFloat before, " -> ", showFloat after,
    " train_ms=", showDouble (t1 - t0)])
  when (after >= before) (panic "training did not reduce loss")
  sample <- generate model 48 "fasths "
  putStrLn sample
  saveWeights "build/tiny.fhk" (weights model)
  fresh <- initModel
  loadWeights "build/tiny.fhk" (weights fresh)
  replay <- generate fresh 48 "fasths "
  if sample == replay then putStrLn "model reload OK" else panic "model reload mismatch"
