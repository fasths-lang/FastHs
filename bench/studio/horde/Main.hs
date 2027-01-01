{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-missing-export-lists #-}
module Main (main) where

import Prelude

import Control.DeepSeq (NFData (..), force)
import Control.Exception (evaluate)
import Data.Array.Nested qualified as Nested
import Data.Array.Nested.Ranked.Shape
import Data.Bits ((.&.), shiftR)
import Data.Int (Int64)
import Data.IORef (newIORef, readIORef)
import Data.Vector.Storable qualified as VS
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Exts (noinline)
import GHC.Stats (RTSStats (..), getRTSStats, getRTSStatsEnabled)
import Numeric (showGFloat)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Mem (performMinorGC)
import Text.Printf (printf)

import HordeAd
import HordeAd.ADEngine
import HordeAd.Core.Adaptor (toTarget, fromTarget)
import HordeAd.Core.Ast (AstArtifactFwd (..), AstArtifactRev (..))
import HordeAd.Core.AstEngine (simplifyArtifactFwd, simplifyArtifactRev)
import HordeAd.Core.CarriersConcrete (Concrete (..), rtoVector)
import HordeAd.Core.TensorKind (FullShapeTK (..))
import HordeAd.Core.Types (TKR, TKScalar, TKProduct)

-- Portable signed-safe 31-bit LCG dyadic stream matching reverse_spec.py.
lcgStorable :: Int64 -> Int -> Double -> VS.Vector Double
lcgStorable seed count denom =
  VS.unfoldrN count step (seed .&. 0x7fffffff)
  where
    step :: Int64 -> Maybe (Double, Int64)
    step !s =
      let !s1 = (1103515245 * s + 12345) .&. 0x7fffffff
          !v = fromIntegral (((s1 `shiftR` 16) .&. 255) - 128) / denom
      in Just (v, s1)

rosenbrockVec :: Int -> VS.Vector Double
rosenbrockVec n =
  VS.generate n $ \i ->
    fromIntegral (((17 * i) `rem` 127) - 63) / 64.0

parseDims :: String -> [Int]
parseDims s = map read (splitBy 'x' s)
  where
    splitBy :: Char -> String -> [String]
    splitBy sep str = case break (== sep) str of
      (a, [])     -> [a]
      (a, _:rest) -> a : splitBy sep rest

readVmHwmKib :: IO Int
readVmHwmKib = do
  txt <- readFile "/proc/self/status"
  let ls = filter (isPrefix "VmHWM:") (lines txt)
  case ls of
    (l:_) -> case words l of
      (_:num:_) -> pure (read num)
      _         -> pure (-1)
    [] -> pure (-1)
  where
    isPrefix [] _ = True
    isPrefix _ [] = False
    isPrefix (p:ps) (c:cs) = p == c && isPrefix ps cs

-- AstTensor and AstArtifact* are compiled with StrictData in horde-ad;
-- only artPrimalRev/artPrimalFwd carry a lazy (~) annotation, so forcing
-- both fields to WHNF forces the entire simplified symbolic AST without
-- string-formatting embedded Concrete arrays.
forceRevArtifact :: AstArtifactRev x z -> IO ()
forceRevArtifact (AstArtifactRev v1 v2 d p) = evaluate (v1 `seq` v2 `seq` d `seq` p `seq` ())

forceFwdArtifact :: AstArtifactFwd x z -> IO ()
forceFwdArtifact (AstArtifactFwd v1 v2 d p) = evaluate (v1 `seq` v2 `seq` d `seq` p `seq` ())

sumVec :: VS.Vector Double -> Double
sumVec = VS.foldl' (+) 0.0

emitDouble :: Double -> IO ()
emitDouble x = putStrLn (printf "%.17g" x)

emitVec :: VS.Vector Double -> IO ()
emitVec v = VS.mapM_ emitDouble v

emitMetricsAndOutputs
  :: Word -> Word -> Word -> Word
  -> Int -> Int -> Double -> [VS.Vector Double]
  -> IO ()
emitMetricsAndOutputs coldNs traceNs firstNs warmedNs warmup iters sink outputs = do
  vmHwm <- readVmHwmKib
  statsOn <- getRTSStatsEnabled
  (allocB, maxLiveB, maxMemB, gcCount) <-
    if statsOn
      then do
        performMinorGC
        st <- getRTSStats
        pure (allocated_bytes st, max_live_bytes st, max_mem_in_use_bytes st, gcs st)
      else pure (0, 0, 0, 0)
  putStrLn $ "cold_setup_ns " ++ show coldNs
  putStrLn $ "trace_compile_ns " ++ show traceNs
  putStrLn $ "first_exec_ns " ++ show firstNs
  putStrLn $ "warmed_total_ns " ++ show warmedNs
  putStrLn $ "warmup " ++ show warmup
  putStrLn $ "iters " ++ show iters
  putStrLn $ "sink " ++ showGFloat (Just 17) sink ""
  putStrLn $ "vm_hwm_kib " ++ show vmHwm
  putStrLn $ "metric ghc_allocated_bytes " ++ show allocB
  putStrLn $ "metric ghc_max_live_bytes " ++ show maxLiveB
  putStrLn $ "metric ghc_max_mem_in_use_bytes " ++ show maxMemB
  putStrLn $ "metric ghc_gcs " ++ show gcCount
  let totalLen = sum (map VS.length outputs)
  putStrLn $ "OUTPUTS " ++ show totalLen
  mapM_ emitVec outputs

runBaseline :: IO ()
runBaseline = do
  vmHwm <- readVmHwmKib
  statsOn <- getRTSStatsEnabled
  (allocB, maxLiveB, maxMemB, gcCount) <-
    if statsOn
      then do
        performMinorGC
        st <- getRTSStats
        pure (allocated_bytes st, max_live_bytes st, max_mem_in_use_bytes st, gcs st)
      else pure (0, 0, 0, 0)
  putStrLn "mode baseline"
  putStrLn $ "vm_hwm_kib " ++ show vmHwm
  putStrLn $ "metric ghc_allocated_bytes " ++ show allocB
  putStrLn $ "metric ghc_max_live_bytes " ++ show maxLiveB
  putStrLn $ "metric ghc_max_mem_in_use_bytes " ++ show maxMemB
  putStrLn $ "metric ghc_gcs " ++ show gcCount
  putStrLn "END"

-- Prevent GHC from floating pure artifact evaluation out of timed loops.
evalRevNoInline
  :: AstArtifactRev (TKR 1 Double) (TKScalar Double)
  -> Concrete (TKR 1 Double)
  -> (Concrete (TKScalar Double), Concrete (TKR 1 Double))
evalRevNoInline art inp = noinline revInterpretArtifact art inp Nothing
{-# NOINLINE evalRevNoInline #-}

evalLsNoInline
  :: AstArtifactRev (TKProduct (TKR 2 Double) (TKR 1 Double)) (TKScalar Double)
  -> Concrete (TKProduct (TKR 2 Double) (TKR 1 Double))
  -> (Concrete (TKScalar Double), Concrete (TKProduct (TKR 2 Double) (TKR 1 Double)))
evalLsNoInline art inp = noinline revInterpretArtifact art inp Nothing
{-# NOINLINE evalLsNoInline #-}

evalJvpNoInline
  :: AstArtifactFwd (TKProduct (TKR 2 Double) (TKR 1 Double)) (TKR 2 Double)
  -> Concrete (TKProduct (TKR 2 Double) (TKR 1 Double))
  -> Concrete (TKProduct (TKR 2 Double) (TKR 1 Double))
  -> (Concrete (TKR 2 Double), Concrete (TKR 2 Double))
evalJvpNoInline art inp ds = noinline fwdInterpretArtifact art inp ds
{-# NOINLINE evalJvpNoInline #-}

evalVjpNoInline
  :: AstArtifactRev (TKProduct (TKR 2 Double) (TKR 1 Double)) (TKR 2 Double)
  -> Concrete (TKProduct (TKR 2 Double) (TKR 1 Double))
  -> Concrete (TKR 2 Double)
  -> (Concrete (TKR 2 Double), Concrete (TKProduct (TKR 2 Double) (TKR 1 Double)))
evalVjpNoInline art inp cot = noinline revInterpretArtifact art inp (Just cot)
{-# NOINLINE evalVjpNoInline #-}

runRosenbrock :: Int -> Int -> Int -> IO ()
runRosenbrock n warmup iters = do
  t0 <- getMonotonicTimeNSec
  let !xArr = Nested.rfromVector (n :$: ZSR) (rosenbrockVec n)
      !xCon = Concrete xArr :: Concrete (TKR 1 Double)
  !_ <- evaluate (rnf xCon)
  t1 <- getMonotonicTimeNSec

  let oneV = rreplicate0N ((n - 1) :$: ZSR) (kconcrete (1.0 :: Double))
      c100V = rreplicate0N ((n - 1) :$: ZSR) (kconcrete (100.0 :: Double))
      obj :: AstTensor AstMethodLet FullSpan (TKR 1 Double)
          -> AstTensor AstMethodLet FullSpan (TKScalar Double)
      obj x =
        tlet (rslice 0 (n - 1) x) $ \x0 ->
        tlet (rslice 1 (n - 1) x - x0 * x0) $ \a ->
        tlet (oneV - x0) $ \b ->
          rsum0 (c100V * a * a + b * b)
      xftk = FTKR (n :$: ZSR) FTKScalar
      !art = simplifyArtifactRev (revArtifactAdapt IgnoreIncomingCotangent obj xftk)
  !_ <- forceRevArtifact art
  t2 <- getMonotonicTimeNSec

  inpRef <- newIORef xCon
  t3 <- getMonotonicTimeNSec
  inp0 <- readIORef inpRef
  let !(p0, g0) = evalRevNoInline art inp0
      !s0 = unConcrete p0 + sumVec (rtoVector g0)
  !_ <- evaluate s0
  t4 <- getMonotonicTimeNSec

  let goWarm 0 !acc = pure acc
      goWarm k !acc = do
        inp <- readIORef inpRef
        let !(pv, gv) = evalRevNoInline art inp
            !sv = unConcrete pv + sumVec (rtoVector gv)
        goWarm (k - 1) (acc + sv)
  !wSink <- goWarm warmup 0.0

  t5 <- getMonotonicTimeNSec
  let goTimed 0 !acc !lastRes = pure (acc, lastRes)
      goTimed k !acc _ = do
        inp <- readIORef inpRef
        let !(pv, gv) = evalRevNoInline art inp
            !sv = unConcrete pv + sumVec (rtoVector gv)
        goTimed (k - 1) (acc + sv) (pv, gv)
  !(sink, (lastP, lastG)) <- goTimed iters 0.0 (p0, g0)
  !_ <- evaluate sink
  t6 <- getMonotonicTimeNSec

  let coldNs = fromIntegral (t1 - t0)
      traceNs = fromIntegral (t2 - t1)
      firstNs = max 1 (fromIntegral (t4 - t3))
      warmedNs = max 1 (fromIntegral (t6 - t5))
      outVal = VS.singleton (unConcrete lastP)
      outGrad = rtoVector lastG
  emitMetricsAndOutputs coldNs traceNs firstNs warmedNs warmup iters
    (sink + 0.0 * (s0 + wSink)) [outVal, outGrad]

runLeastSquares :: Int -> Int -> Int -> Int -> Int -> IO ()
runLeastSquares m k p warmup iters = do
  let na = m * k
      nw = k * p
      nb = p
      ny = m * p
      inv2mp = 1.0 / fromIntegral (2 * m * p)
  t0 <- getMonotonicTimeNSec
  let !raw = lcgStorable 20260029 (na + nw + nb + ny) 128.0
      !aArr = Nested.rfromVector (m :$: k :$: ZSR) (VS.slice 0 na raw)
      !wCon = Concrete (Nested.rfromVector (k :$: p :$: ZSR) (VS.slice na nw raw)) :: Concrete (TKR 2 Double)
      !bCon = Concrete (Nested.rfromVector (p :$: ZSR) (VS.slice (na + nw) nb raw)) :: Concrete (TKR 1 Double)
      !yArr = Nested.rfromVector (m :$: p :$: ZSR) (VS.slice (na + nw + nb) ny raw)
      !params = toTarget @Concrete (wCon, bCon)
  !_ <- evaluate (rnf (params, Concrete aArr :: Concrete (TKR 2 Double), Concrete yArr :: Concrete (TKR 2 Double)))
  t1 <- getMonotonicTimeNSec

  let obj :: ( AstTensor AstMethodLet FullSpan (TKR 2 Double)
             , AstTensor AstMethodLet FullSpan (TKR 1 Double) )
          -> AstTensor AstMethodLet FullSpan (TKScalar Double)
      obj (w, b) =
        let aT = rconcrete aArr
            yT = rconcrete yArr
        in tlet (rmatmul2 aT w + rreplicate m b - yT) $ \res ->
             rsum0 (res * res) * kconcrete inv2mp
      xftk = FTKProduct (FTKR (k :$: p :$: ZSR) FTKScalar) (FTKR (p :$: ZSR) FTKScalar)
      !art = simplifyArtifactRev (revArtifactAdapt IgnoreIncomingCotangent obj xftk)
  !_ <- forceRevArtifact art
  t2 <- getMonotonicTimeNSec

  inpRef <- newIORef params
  let consume (pv, gPair) =
        let (gw, gb) = fromTarget @Concrete gPair :: (Concrete (TKR 2 Double), Concrete (TKR 1 Double))
        in unConcrete pv + sumVec (rtoVector gw) + sumVec (rtoVector gb)

  t3 <- getMonotonicTimeNSec
  inp0 <- readIORef inpRef
  let !res0 = evalLsNoInline art inp0
      !s0 = consume res0
  !_ <- evaluate s0
  t4 <- getMonotonicTimeNSec

  let goWarm 0 !acc = pure acc
      goWarm n0 !acc = do
        inp <- readIORef inpRef
        let !sv = consume (evalLsNoInline art inp)
        goWarm (n0 - 1) (acc + sv)
  !wSink <- goWarm warmup 0.0

  t5 <- getMonotonicTimeNSec
  let goTimed 0 !acc !lastR = pure (acc, lastR)
      goTimed n0 !acc _ = do
        inp <- readIORef inpRef
        let !r = evalLsNoInline art inp
            !sv = consume r
        goTimed (n0 - 1) (acc + sv) r
  !(sink, (lastP, lastG)) <- goTimed iters 0.0 res0
  !_ <- evaluate sink
  t6 <- getMonotonicTimeNSec

  let (gW, gB) = fromTarget @Concrete lastG :: (Concrete (TKR 2 Double), Concrete (TKR 1 Double))
      coldNs = fromIntegral (t1 - t0)
      traceNs = fromIntegral (t2 - t1)
      firstNs = max 1 (fromIntegral (t4 - t3))
      warmedNs = max 1 (fromIntegral (t6 - t5))
  emitMetricsAndOutputs coldNs traceNs firstNs warmedNs warmup iters
    (sink + 0.0 * (s0 + wSink))
    [VS.singleton (unConcrete lastP), rtoVector gW, rtoVector gB]

basisStorable :: Int -> Int -> VS.Vector Double
basisStorable n idx = VS.generate n (\i -> if i == idx then 1.0 else 0.0)

runTensorJvp :: Int -> Int -> Int -> Int -> Int -> Int -> IO ()
runTensorJvp m k p warmup iters basisIdx = do
  let nx = m * k
      nw = k * p
      nb = p
      nin = nw + nb
      nout = m * p
  t0 <- getMonotonicTimeNSec
  let !raw = lcgStorable 20260030 (nx + 2 * nin + nout) 256.0
      !xArr = Nested.rfromVector (m :$: k :$: ZSR) (VS.slice 0 nx raw)
      !wCon = Concrete (Nested.rfromVector (k :$: p :$: ZSR) (VS.slice nx nw raw)) :: Concrete (TKR 2 Double)
      !bCon = Concrete (Nested.rfromVector (p :$: ZSR) (VS.slice (nx + nw) nb raw)) :: Concrete (TKR 1 Double)
      !dwVec = if basisIdx >= 0 then basisStorable nw basisIdx else VS.slice (nx + nin) nw raw
      !dbVec = if basisIdx >= 0 then basisStorable nb (basisIdx - nw) else VS.slice (nx + nin + nw) nb raw
      !dwCon = Concrete (Nested.rfromVector (k :$: p :$: ZSR) dwVec) :: Concrete (TKR 2 Double)
      !dbCon = Concrete (Nested.rfromVector (p :$: ZSR) dbVec) :: Concrete (TKR 1 Double)
      !params = toTarget @Concrete (wCon, bCon)
      !tangents = toTarget @Concrete (dwCon, dbCon)
  !_ <- evaluate (rnf (params, tangents, Concrete xArr :: Concrete (TKR 2 Double)))
  t1 <- getMonotonicTimeNSec

  let obj :: ( AstTensor AstMethodLet FullSpan (TKR 2 Double)
             , AstTensor AstMethodLet FullSpan (TKR 1 Double) )
          -> AstTensor AstMethodLet FullSpan (TKR 2 Double)
      obj (w, b) = tanh (rmatmul2 (rconcrete xArr) w + rreplicate m b)
      xftk = FTKProduct (FTKR (k :$: p :$: ZSR) FTKScalar) (FTKR (p :$: ZSR) FTKScalar)
      !art = simplifyArtifactFwd (fwdArtifactAdapt obj xftk)
  !_ <- forceFwdArtifact art
  t2 <- getMonotonicTimeNSec

  inpRef <- newIORef (params, tangents)
  let consume (zv, dzv) = sumVec (rtoVector zv) + sumVec (rtoVector dzv)

  t3 <- getMonotonicTimeNSec
  (p0, d0) <- readIORef inpRef
  let !res0 = evalJvpNoInline art p0 d0
      !s0 = consume res0
  !_ <- evaluate s0
  t4 <- getMonotonicTimeNSec

  let goWarm 0 !acc = pure acc
      goWarm n0 !acc = do
        (pa, da) <- readIORef inpRef
        let !sv = consume (evalJvpNoInline art pa da)
        goWarm (n0 - 1) (acc + sv)
  !wSink <- goWarm warmup 0.0

  t5 <- getMonotonicTimeNSec
  let goTimed 0 !acc !lastR = pure (acc, lastR)
      goTimed n0 !acc _ = do
        (pa, da) <- readIORef inpRef
        let !r = evalJvpNoInline art pa da
            !sv = consume r
        goTimed (n0 - 1) (acc + sv) r
  !(sink, (lastZ, lastDZ)) <- goTimed iters 0.0 res0
  !_ <- evaluate sink
  t6 <- getMonotonicTimeNSec

  let coldNs = fromIntegral (t1 - t0)
      traceNs = fromIntegral (t2 - t1)
      firstNs = max 1 (fromIntegral (t4 - t3))
      warmedNs = max 1 (fromIntegral (t6 - t5))
  emitMetricsAndOutputs coldNs traceNs firstNs warmedNs warmup iters
    (sink + 0.0 * (s0 + wSink))
    [rtoVector lastZ, rtoVector lastDZ]

runTensorVjp :: Int -> Int -> Int -> Int -> Int -> Int -> IO ()
runTensorVjp m k p warmup iters basisIdx = do
  let nx = m * k
      nw = k * p
      nb = p
      nin = nw + nb
      nout = m * p
  t0 <- getMonotonicTimeNSec
  let !raw = lcgStorable 20260030 (nx + 2 * nin + nout) 256.0
      !xArr = Nested.rfromVector (m :$: k :$: ZSR) (VS.slice 0 nx raw)
      !wCon = Concrete (Nested.rfromVector (k :$: p :$: ZSR) (VS.slice nx nw raw)) :: Concrete (TKR 2 Double)
      !bCon = Concrete (Nested.rfromVector (p :$: ZSR) (VS.slice (nx + nw) nb raw)) :: Concrete (TKR 1 Double)
      !cotVec = if basisIdx >= 0 then basisStorable nout basisIdx else VS.slice (nx + 2 * nin) nout raw
      !cotCon = Concrete (Nested.rfromVector (m :$: p :$: ZSR) cotVec) :: Concrete (TKR 2 Double)
      !params = toTarget @Concrete (wCon, bCon)
  !_ <- evaluate (rnf (params, cotCon, Concrete xArr :: Concrete (TKR 2 Double)))
  t1 <- getMonotonicTimeNSec

  let obj :: ( AstTensor AstMethodLet FullSpan (TKR 2 Double)
             , AstTensor AstMethodLet FullSpan (TKR 1 Double) )
          -> AstTensor AstMethodLet FullSpan (TKR 2 Double)
      obj (w, b) = tanh (rmatmul2 (rconcrete xArr) w + rreplicate m b)
      xftk = FTKProduct (FTKR (k :$: p :$: ZSR) FTKScalar) (FTKR (p :$: ZSR) FTKScalar)
      !art = simplifyArtifactRev (revArtifactAdaptDt obj xftk)
  !_ <- forceRevArtifact art
  t2 <- getMonotonicTimeNSec

  inpRef <- newIORef (params, cotCon)
  let consume (zv, gPair) =
        let (gw, gb) = fromTarget @Concrete gPair :: (Concrete (TKR 2 Double), Concrete (TKR 1 Double))
        in sumVec (rtoVector zv) + sumVec (rtoVector gw) + sumVec (rtoVector gb)

  t3 <- getMonotonicTimeNSec
  (p0, c0) <- readIORef inpRef
  let !res0 = evalVjpNoInline art p0 c0
      !s0 = consume res0
  !_ <- evaluate s0
  t4 <- getMonotonicTimeNSec

  let goWarm 0 !acc = pure acc
      goWarm n0 !acc = do
        (pa, ca) <- readIORef inpRef
        let !sv = consume (evalVjpNoInline art pa ca)
        goWarm (n0 - 1) (acc + sv)
  !wSink <- goWarm warmup 0.0

  t5 <- getMonotonicTimeNSec
  let goTimed 0 !acc !lastR = pure (acc, lastR)
      goTimed n0 !acc _ = do
        (pa, ca) <- readIORef inpRef
        let !r = evalVjpNoInline art pa ca
            !sv = consume r
        goTimed (n0 - 1) (acc + sv) r
  !(sink, (lastZ, lastG)) <- goTimed iters 0.0 res0
  !_ <- evaluate sink
  t6 <- getMonotonicTimeNSec

  let (gW, gB) = fromTarget @Concrete lastG :: (Concrete (TKR 2 Double), Concrete (TKR 1 Double))
      coldNs = fromIntegral (t1 - t0)
      traceNs = fromIntegral (t2 - t1)
      firstNs = max 1 (fromIntegral (t4 - t3))
      warmedNs = max 1 (fromIntegral (t6 - t5))
  emitMetricsAndOutputs coldNs traceNs firstNs warmedNs warmup iters
    (sink + 0.0 * (s0 + wSink))
    [rtoVector lastZ, rtoVector gW, rtoVector gB]

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--baseline"] -> runBaseline
    ["--ad", workload, sizeStr, variant, warmupStr, itersStr, basisStr] -> do
      if variant /= "ast"
        then hPutStrLn stderr ("unsupported variant: " ++ variant) >> exitFailure
        else do
          let dims = parseDims sizeStr
              warmup = read warmupStr
              iters = read itersStr
              basisIdx = read basisStr
          case (workload, dims) of
            ("rosenbrock_grad", [n]) -> runRosenbrock n warmup iters
            ("least_squares_grad", [m, k, p]) -> runLeastSquares m k p warmup iters
            ("tensor_jvp", [m, k, p]) -> runTensorJvp m k p warmup iters basisIdx
            ("tensor_vjp", [m, k, p]) -> runTensorVjp m k p warmup iters basisIdx
            _ -> hPutStrLn stderr ("invalid workload/shape: " ++ workload ++ " " ++ sizeStr) >> exitFailure
    _ -> hPutStrLn stderr "usage: horde-reverse --baseline | --ad <workload> <size> <variant> <warmup> <iters> <basis>" >> exitFailure
