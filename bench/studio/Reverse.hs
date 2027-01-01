module Main where
import Numeric.Reverse
import Numeric.AutoDiff (Dual(..), constant)
import qualified Data.Tensor as T
import qualified Data.Vector as V
import System.Environment (getArgs)
import System.Region (remainingRegionBytes)
import System.Time (getMonotonicNs)

get :: Maybe a -> a
get (Just x) = x
get Nothing = panic "missing result"

-- Legacy explicit Rosenbrock tape: sum_i [100*(x[i+1]-x[i]^2)^2 + (1-x[i])^2]
graph :: Int -> Tape
graph n =
  let base = n + 3
      link i =
        let p = base + 8 * i
        in [Mul i i, Sub (i + 1) p, Mul (p + 1) (p + 1), Mul (n + 1) (p + 2),
            Sub n i, Mul (p + 4) (p + 4), Add (p + 3) (p + 5), Add (p - 1) (p + 6)]
      nodes = map Input [0..n-1] ++ [Literal 1, Literal 100, Literal 0] ++ concatMap link [0..n-2]
  in case compile n nodes of
       Just t -> t
       Nothing -> panic "invalid graph"

traced :: Int -> Tape
traced n =
  let term x y = let a = y - x * x
                     b = 1 - x
                 in 100 * (a * a) + b * b
      chain xs = foldl (+) 0 (zipWith term xs (tail xs))
  in case compileFunction n (24 * n) chain of
       Just t -> t
       Nothing -> panic "tracing failed"

emitVec :: V.Vector Double -> IO ()
emitVec v =
  let n = V.length v
      go i = if i == n then return () else printDouble (v V.! i) >> go (i + 1)
  in go 0

emitList :: [Double] -> IO ()
emitList xs = emitVec (V.fromList xs)

sumList :: [Double] -> Double
sumList xs =
  let go [] acc = acc
      go (y:ys) acc = go ys (acc + y)
  in go xs 0.0

one :: Tape -> [Double] -> [Double] -> Bool -> IO ()
one tape xs ds second = withRegion 67108864 $ do
  t <- getMonotonicNs
  let output = if second then fmap (\(_,_,h) -> h) (hessianVector tape xs ds)
               else fmap snd (valueGradient tape xs)
  u <- getMonotonicNs
  printInt (u - t)
  case output of
    Just ys -> emitList ys
    Nothing -> panic "evaluation failed"

-- Parse a decimal integer (optional leading '-').
parseIntStr :: String -> Int
parseIntStr s =
  let go [] acc = acc
      go (c:cs) acc =
        let d = ord c - ord '0'
        in if d < 0 || d > 9 then panic "invalid integer"
           else go cs (acc * 10 + d)
  in case s of
       [] -> panic "empty integer"
       ('-':cs) -> if null cs then panic "invalid negative" else negate (go cs 0)
       _ -> go s 0

splitBy :: Char -> String -> [String]
splitBy sep s =
  let go [] cur acc = reverse (reverse cur : acc)
      go (c:cs) cur acc =
        if c == sep then go cs [] (reverse cur : acc)
        else go cs (c : cur) acc
  in go s [] []

parseDims :: String -> [Int]
parseDims s = map parseIntStr (splitBy 'x' s)

-- Portable signed-safe 31-bit LCG dyadic generator matching reverse_spec.py.
lcgVec :: Int -> Int -> Double -> V.Vector Double
lcgVec seed count denom =
  let go i s buf =
        if i == count then V.fromList buf
        else let s1 = andI (1103515245 * s + 12345) 2147483647
                 v = fromIntegral (andI (shrI s1 16) 255 - 128) / denom
             in go (i + 1) s1 (primListPoke buf i v)
  in if count == 0 then V.fromList []
     else go 0 (andI seed 2147483647) (primListAlloc count)

vecSliceList :: V.Vector Double -> Int -> Int -> [Double]
vecSliceList v start len = V.toList (V.slice start len v)

-- Build explicit scalar tape for rectangular least-squares loss (#29):
--   R[i,j] = sum_t A[i,t]*W[t,j] + b[j] - Y[i,j]
--   L = (1 / (2*m*p)) * sum_{i,j} R[i,j]^2
-- Inputs: W (k*p) ++ b (p). A and Y are embedded as Literal nodes.
lsGraph :: Int -> Int -> Int -> V.Vector Double -> V.Vector Double -> Tape
lsGraph m k p aVec yVec =
  let nw = k * p
      nin = nw + p
      na = m * k
      ny = m * p
      baseA = nin
      baseY = baseA + na
      idxScale = baseY + ny
      initNodes =
        map Input [0..nin-1]
        ++ map (\idx -> Literal (aVec V.! idx)) [0..na-1]
        ++ map (\idx -> Literal (yVec V.! idx)) [0..ny-1]
        ++ [Literal (1.0 / fromIntegral (2 * m * p))]
      startIdx = idxScale + 1
      emit n0 (idx, acc) = (idx, (idx + 1, n0 : acc))
      dotNode i j t dotIdx st =
        if t == k then (dotIdx, st)
        else let aIdx = baseA + i * k + t
                 wIdx = t * p + j
                 (pIdx, st1) = emit (Mul aIdx wIdx) st
             in if t == 0 then dotNode i j (t + 1) pIdx st1
                else let (sIdx, st2) = emit (Add dotIdx pIdx) st1
                     in dotNode i j (t + 1) sIdx st2
      loopIJ i j sumIdx st =
        if i == m then
          let (_, (_, revFinal)) = emit (Mul sumIdx idxScale) st
          in get (compile nin (reverse revFinal))
        else if j == p then loopIJ (i + 1) 0 sumIdx st
        else let (dIdx, st1) = dotNode i j 0 (-1) st
                 (qIdx, st2) = emit (Add dIdx (nw + j)) st1
                 (rIdx, st3) = emit (Sub qIdx (baseY + i * p + j)) st2
                 (sqIdx, st4) = emit (Mul rIdx rIdx) st3
             in if sumIdx < 0 then loopIJ i (j + 1) sqIdx st4
                else let (sIdx, st5) = emit (Add sumIdx sqIdx) st4
                     in loopIJ i (j + 1) sIdx st5
  in loopIJ 0 0 (-1) (startIdx, reverse initNodes)

-- Traced Data.Tensor + Numeric.Reverse.Expr version of rectangular least-squares (#29).
lsTraced :: Int -> Int -> Int -> V.Vector Double -> V.Vector Double -> Tape
lsTraced m k p aVec yVec =
  let nw = k * p
      nin = nw + p
      budget = 8 * m * p * (k + 4) + nin + 64
      yT = get (T.generate [m, p] (\ix -> literal (yVec V.! (head ix * p + last ix))))
      scale = literal (1.0 / fromIntegral (2 * m * p))
      fn xs =
        let xVec = V.fromList xs
            dot i j t acc =
              if t == k then acc
              else let term = literal (aVec V.! (i * k + t)) * (xVec V.! (t * p + j))
                   in if t == 0 then dot i j (t + 1) term
                      else dot i j (t + 1) (acc + term)
            prodT = get (T.generate [m, p] (\ix -> dot (head ix) (last ix) 0 (literal 0)))
            biasT = get (T.generate [p] (\ix -> xVec V.! (nw + head ix)))
            withBias = get (T.zipWithBroadcast (+) prodT biasT)
            resT = get (T.zipWithBroadcast (-) withBias yT)
            rowSums = get (T.reduce (\acc r -> acc + r * r) (literal 0) 1 resT)
            total = head (T.values (get (T.reduce (+) (literal 0) 0 rowSums)))
        in total * scale
  in case compileFunction nin budget fn of
       Just t -> t
       Nothing -> panic "least-squares tracing failed"

-- Forward-mode Dual sweep for tensor JVP of Z = tanh(X @ W + b) (#30).
vpJvpEval :: Int -> Int -> Int -> V.Vector Double -> V.Vector Double -> V.Vector Double -> V.Vector Double -> V.Vector Double -> [Double]
vpJvpEval m k p xVec wVec bVec dwVec dbVec =
  let nOut = m * p
      wDual = V.generate (k * p) (\idx -> Dual (wVec V.! idx) (dwVec V.! idx))
      bDual = V.generate p (\j -> Dual (bVec V.! j) (dbVec V.! j))
      dotDual i j t acc =
        if t == k then acc
        else let a = Dual (xVec V.! (i * k + t)) 0.0
                 w = wDual V.! (t * p + j)
             in dotDual i j (t + 1) (acc + a * w)
      go i j zBuf dzBuf =
        if i == m then zBuf ++ dzBuf
        else if j == p then go (i + 1) 0 zBuf dzBuf
        else let u = dotDual i j 0 (constant 0) + (bDual V.! j)
                 Dual z dz = tanh u
                 pos = i * p + j
             in go i (j + 1) (primListPoke zBuf pos z) (primListPoke dzBuf pos dz)
  in go 0 0 (primListAlloc nOut) (primListAlloc nOut)

-- Fallback scalar inner-product pullback tape for tensor VJP (#30):
--   g(W, b, cotZ) = sum_{i,j} cotZ[i,j] * tanh((X @ W)[i,j] + b[j])
-- Its gradient w.r.t. (W, b, cotZ) returns (bar_W, bar_b, Z).
vpVjpGraph :: Int -> Int -> Int -> V.Vector Double -> Tape
vpVjpGraph m k p xVec =
  let nw = k * p
      nb = p
      nout = m * p
      nin = nw + nb + nout
      nx = m * k
      cotBase = nw + nb
      baseX = nin
      initNodes =
        map Input [0..nin-1]
        ++ map (\idx -> Literal (xVec V.! idx)) [0..nx-1]
      startIdx = baseX + nx
      emit n0 (idx, acc) = (idx, (idx + 1, n0 : acc))
      dotNode i j t dotIdx st =
        if t == k then (dotIdx, st)
        else let xIdx = baseX + i * k + t
                 wIdx = t * p + j
                 (pIdx, st1) = emit (Mul xIdx wIdx) st
             in if t == 0 then dotNode i j (t + 1) pIdx st1
                else let (sIdx, st2) = emit (Add dotIdx pIdx) st1
                     in dotNode i j (t + 1) sIdx st2
      loopIJ i j sumIdx st =
        if i == m then
          let (_, revFinal) = st
          in get (compile nin (reverse revFinal))
        else if j == p then loopIJ (i + 1) 0 sumIdx st
        else let (dIdx, st1) = dotNode i j 0 (-1) st
                 (uIdx, st2) = emit (Add dIdx (nw + j)) st1
                 (zIdx, st3) = emit (Tanh uIdx) st2
                 (tIdx, st4) = emit (Mul (cotBase + i * p + j) zIdx) st3
             in if sumIdx < 0 then loopIJ i (j + 1) tIdx st4
                else let (sIdx, st5) = emit (Add sumIdx tIdx) st4
                     in loopIJ i (j + 1) sIdx st5
  in loopIJ 0 0 (-1) (startIdx, reverse initNodes)

printKV :: String -> Int -> IO ()
printKV key val = putStr key >> putStr " " >> printInt val

printMetric :: String -> Int -> IO ()
printMetric key val = putStr "metric " >> putStr key >> putStr " " >> printInt val

emitReportHeader :: Int -> Int -> Int -> Int -> Int -> Int -> Double -> Int -> Int -> Int -> IO ()
emitReportHeader coldNs traceNs firstNs warmedNs warmup iters sink regSetup regEval nodes = do
  printKV "cold_setup_ns" coldNs
  printKV "trace_compile_ns" traceNs
  printKV "first_exec_ns" firstNs
  printKV "warmed_total_ns" warmedNs
  printKV "warmup" warmup
  printKV "iters" iters
  putStr "sink " >> printDouble sink
  printKV "vm_hwm_kib" (-1)
  printMetric "region_setup_bytes" regSetup
  printMetric "region_eval_bytes" regEval
  printMetric "tape_nodes" nodes

evalTapeSink :: Tape -> [Double] -> IO Double
evalTapeSink tape inputs = withRegion 134217728 $ do
  let (val, grad) = get (valueGradient tape inputs)
  return (val + sumList grad)

evalTapeRegBytes :: Tape -> [Double] -> IO Int
evalTapeRegBytes tape inputs = withRegion 134217728 $ do
  r0 <- remainingRegionBytes
  let (val, grad) = get (valueGradient tape inputs)
      s = val + sumList grad
  r1 <- remainingRegionBytes
  return (if s == s then r0 - r1 else -1)

emitTapeOutputs :: Tape -> [Double] -> IO ()
emitTapeOutputs tape inputs = withRegion 134217728 $ do
  let (val, grad) = get (valueGradient tape inputs)
      out = val : grad
  printKV "OUTPUTS" (length out)
  emitList out

evalVjpFallbackSink :: Tape -> Int -> Int -> Int -> [Double] -> IO Double
evalVjpFallbackSink tape nw nb nout inputs = withRegion 134217728 $ do
  let (_, grad) = get (valueGradient tape inputs)
      gVec = V.fromList grad
      barW = vecSliceList gVec 0 nw
      barB = vecSliceList gVec nw nb
      zVal = vecSliceList gVec (nw + nb) nout
  return (sumList zVal + sumList barW + sumList barB)

evalVjpFallbackRegBytes :: Tape -> Int -> Int -> Int -> [Double] -> IO Int
evalVjpFallbackRegBytes tape nw nb nout inputs = withRegion 134217728 $ do
  r0 <- remainingRegionBytes
  let (_, grad) = get (valueGradient tape inputs)
      gVec = V.fromList grad
      s = sumList (vecSliceList gVec 0 (nw + nb + nout))
  r1 <- remainingRegionBytes
  return (if s == s then r0 - r1 else -1)

emitVjpFallbackOutputs :: Tape -> Int -> Int -> Int -> [Double] -> IO ()
emitVjpFallbackOutputs tape nw nb nout inputs = withRegion 134217728 $ do
  let (_, grad) = get (valueGradient tape inputs)
      gVec = V.fromList grad
      barW = vecSliceList gVec 0 nw
      barB = vecSliceList gVec nw nb
      zVal = vecSliceList gVec (nw + nb) nout
      out = zVal ++ barW ++ barB
  printKV "OUTPUTS" (length out)
  emitList out

runRepeat :: Int -> IO Double -> IO Double
runRepeat count action =
  let go k acc =
        if k == 0 then return acc
        else do
          s <- action
          go (k - 1) (acc + s)
  in go count 0.0

basisVec :: Int -> Int -> V.Vector Double
basisVec n idx = V.generate n (\i -> if i == idx then 1.0 else 0.0)

runBaseline :: IO ()
runBaseline = withRegion 1048576 $ do
  r0 <- remainingRegionBytes
  r1 <- remainingRegionBytes
  putStrLn "mode baseline"
  printKV "vm_hwm_kib" (-1)
  printMetric "region_setup_bytes" (r0 - r1)
  printMetric "region_eval_bytes" 0
  printMetric "tape_nodes" 0
  putStrLn "END"

runAd :: String -> String -> String -> Int -> Int -> Int -> IO ()
runAd workload sizeStr variant warmup iters basisIdx = withRegion 402653184 $ do
  let dims = parseDims sizeStr
  if workload == "rosenbrock_grad" then do
    let n = head dims
    r0 <- remainingRegionBytes
    t0 <- getMonotonicNs
    let xs = map (\i -> fromIntegral (rem (i * 17) 127 - 63) / 64) [0..n-1]
        initSum = sumList xs
    t1 <- getMonotonicNs
    let tape = if variant == "expr" then traced n
               else if variant == "explicit" then graph n
               else panic "invalid variant"
        nodes = tapeSize tape
    t2 <- getMonotonicNs
    r1 <- remainingRegionBytes
    let regSetup = r0 - r1
        step = evalTapeSink tape xs
    t3 <- getMonotonicNs
    s0 <- step
    t4 <- getMonotonicNs
    wSink <- runRepeat warmup step
    t5 <- getMonotonicNs
    sink <- runRepeat iters step
    t6 <- getMonotonicNs
    regEval <- evalTapeRegBytes tape xs
    let firstNs = max 1 (t4 - t3)
        warmedNs = max 1 (t6 - t5)
    emitReportHeader (t1 - t0) (t2 - t1) firstNs warmedNs warmup iters
                     (sink + 0.0 * (initSum + s0 + wSink)) regSetup regEval nodes
    emitTapeOutputs tape xs
  else if workload == "least_squares_grad" then do
    let m = dims !! 0
        k = dims !! 1
        p = dims !! 2
        na = m * k
        nw = k * p
        nb = p
        ny = m * p
    r0 <- remainingRegionBytes
    t0 <- getMonotonicNs
    let raw = lcgVec 20260029 (na + nw + nb + ny) 128.0
        aVec = V.slice 0 na raw
        wb = vecSliceList raw na (nw + nb)
        yVec = V.slice (na + nw + nb) ny raw
        initSum = sumList wb
    t1 <- getMonotonicNs
    let tape = if variant == "expr" then lsTraced m k p aVec yVec
               else if variant == "explicit" then lsGraph m k p aVec yVec
               else panic "invalid variant"
        nodes = tapeSize tape
    t2 <- getMonotonicNs
    r1 <- remainingRegionBytes
    let regSetup = r0 - r1
        step = evalTapeSink tape wb
    t3 <- getMonotonicNs
    s0 <- step
    t4 <- getMonotonicNs
    wSink <- runRepeat warmup step
    t5 <- getMonotonicNs
    sink <- runRepeat iters step
    t6 <- getMonotonicNs
    regEval <- evalTapeRegBytes tape wb
    let firstNs = max 1 (t4 - t3)
        warmedNs = max 1 (t6 - t5)
    emitReportHeader (t1 - t0) (t2 - t1) firstNs warmedNs warmup iters
                     (sink + 0.0 * (initSum + s0 + wSink)) regSetup regEval nodes
    emitTapeOutputs tape wb
  else if workload == "tensor_jvp" then do
    if variant /= "explicit" then panic "unsupported variant for tensor_jvp"
    else do
      let m = dims !! 0
          k = dims !! 1
          p = dims !! 2
          nx = m * k
          nw = k * p
          nb = p
          nin = nw + nb
          nout = m * p
      r0 <- remainingRegionBytes
      t0 <- getMonotonicNs
      let raw = lcgVec 20260030 (nx + 2 * nin + nout) 256.0
          xVec = V.slice 0 nx raw
          wVec = V.slice nx nw raw
          bVec = V.slice (nx + nw) nb raw
          dwVec = if basisIdx >= 0 then basisVec nw basisIdx
                  else V.slice (nx + nin) nw raw
          dbVec = if basisIdx >= 0 then basisVec nb (basisIdx - nw)
                  else V.slice (nx + nin + nw) nb raw
          initSum = (xVec V.! 0) + (wVec V.! 0) + (bVec V.! 0)
      t1 <- getMonotonicNs
      r1 <- remainingRegionBytes
      let regSetup = r0 - r1
          step = withRegion 67108864 $ do
            let out = vpJvpEval m k p xVec wVec bVec dwVec dbVec
            return (sumList out)
          measureReg = withRegion 67108864 $ do
            ra <- remainingRegionBytes
            let s = sumList (vpJvpEval m k p xVec wVec bVec dwVec dbVec)
            rb <- remainingRegionBytes
            return (if s == s then ra - rb else -1)
      t3 <- getMonotonicNs
      s0 <- step
      t4 <- getMonotonicNs
      wSink <- runRepeat warmup step
      t5 <- getMonotonicNs
      sink <- runRepeat iters step
      t6 <- getMonotonicNs
      regEval <- measureReg
      let firstNs = max 1 (t4 - t3)
          warmedNs = max 1 (t6 - t5)
      emitReportHeader (t1 - t0) 0 firstNs warmedNs warmup iters
                       (sink + 0.0 * (initSum + s0 + wSink)) regSetup regEval 0
      withRegion 67108864 $ do
        let out = vpJvpEval m k p xVec wVec bVec dwVec dbVec
        printKV "OUTPUTS" (length out)
        emitList out
  else if workload == "tensor_vjp" then do
    if variant /= "explicit" then panic "unsupported variant for tensor_vjp"
    else do
      let m = dims !! 0
          k = dims !! 1
          p = dims !! 2
          nx = m * k
          nw = k * p
          nb = p
          nin = nw + nb
          nout = m * p
      r0 <- remainingRegionBytes
      t0 <- getMonotonicNs
      let raw = lcgVec 20260030 (nx + 2 * nin + nout) 256.0
          xVec = V.slice 0 nx raw
          wb = vecSliceList raw nx nin
          cot = if basisIdx >= 0 then V.toList (basisVec nout basisIdx)
                else vecSliceList raw (nx + 2 * nin) nout
          inputs = wb ++ cot
          initSum = sumList inputs
      t1 <- getMonotonicNs
      let tape = vpVjpGraph m k p xVec
          nodes = tapeSize tape
      t2 <- getMonotonicNs
      r1 <- remainingRegionBytes
      let regSetup = r0 - r1
          step = evalVjpFallbackSink tape nw nb nout inputs
      t3 <- getMonotonicNs
      s0 <- step
      t4 <- getMonotonicNs
      wSink <- runRepeat warmup step
      t5 <- getMonotonicNs
      sink <- runRepeat iters step
      t6 <- getMonotonicNs
      regEval <- evalVjpFallbackRegBytes tape nw nb nout inputs
      let firstNs = max 1 (t4 - t3)
          warmedNs = max 1 (t6 - t5)
      emitReportHeader (t1 - t0) (t2 - t1) firstNs warmedNs warmup iters
                       (sink + 0.0 * (initSum + s0 + wSink)) regSetup regEval nodes
      emitVjpFallbackOutputs tape nw nb nout inputs
  else panic "unknown workload"

runLegacy :: IO ()
runLegacy = withRegion 134217728 $ do
  n <- readInt
  method <- readInt
  if n < 2 || n > 8192 then panic "input size"
  else do
    let xs = map (\i -> fromIntegral (rem (i * 17) 127 - 63) / 64) [0..n-1]
        ds = map (\i -> fromIntegral (rem (i * 11) 61 - 30) / 32) [0..n-1]
        t = if method >= 2 then traced n else graph n
    one t xs ds (odd method)
    one t xs ds (odd method)

main :: IO ()
main = withRegion 536870912 $ do
  args <- getArgs
  case args of
    [] -> runLegacy
    ["--baseline"] -> runBaseline
    ["--ad", workload, sizeStr, variant, warmupStr, itersStr, basisStr] ->
      runAd workload sizeStr variant (parseIntStr warmupStr) (parseIntStr itersStr) (parseIntStr basisStr)
    _ -> panic "invalid arguments"
