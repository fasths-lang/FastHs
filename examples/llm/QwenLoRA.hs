module QwenLoRA where

import AI.LLM
import AI.Qwen
import Control.KUDA
import System.Time (getMonotonicMs)

run :: Str -> FilePath -> FilePath -> FilePath -> IO ()
run mode weights plan output = withKUDA $ do
  dev <- deviceName
  putStrLn dev
  start <- getMonotonicMs
  (model, train, test) <- prepare weights plan
  ready <- getMonotonicMs
  putStrLn (strAppend "prefill_ms=" (showDouble (ready - start)))
  adapter <- newAdapter 8
  if mode == "--eval" then do
    loadAdapter output adapter
    score model adapter test >>= report "loaded test"
  else if mode == "--logits" then do
    trainZ <- nextLogits model adapter train
    testZ <- nextLogits model adapter test
    saveWeights output [trainZ, testZ]
  else fit model train test adapter output

fit :: Qwen -> Batch -> Batch -> Adapter -> FilePath -> IO ()
fit model train test adapter output = do
  before@(initial, _, _) <- score model adapter train
  report "before train" before
  score model adapter test >>= report "before test"
  let loop step =
        if step > 30 then return ()
        else do
          loss <- trainStep model adapter train step 0.003
          when (step `rem` 5 == 0) $
            putStrLn (strConcat ["step=", showInt step, " loss=", showFloat loss])
          loop (step + 1)
  t0 <- getMonotonicMs
  loop 1
  synchronize
  t1 <- getMonotonicMs
  putStrLn (strAppend "train_ms=" (showDouble (t1 - t0)))
  after@(final, _, _) <- score model adapter train
  report "after train" after
  held <- score model adapter test
  report "after test" held
  when (final >= initial) (panic "training did not reduce loss")
  saveAdapter output adapter
  fresh <- newAdapter 8
  loadAdapter output fresh
  replay <- score model fresh test
  if replay == held then putStrLn "adapter reload OK"
  else panic "adapter reload mismatch"

main :: IO ()
main = withRegion (32 * 1024 * 1024) $ do
  args <- getArgs
  case args of
    [w, p, out] -> run "train" (strToChars w) (strToChars p) (strToChars out)
    [mode, w, p, out] | mode == "--eval" || mode == "--logits" ->
      run mode (strToChars w) (strToChars p) (strToChars out)
    _ -> panic "usage: qwen-lora [--eval|--logits] weights.safetensors plan.bin output.fhk"
