module Main where

import qualified Data.Tensor as T
import qualified Numeric.AutoDiff as A
import qualified Numeric.TensorAD as TA

check :: Bool -> Effect [Console] ()
check b = if b then printInt 1 else panic "tensor AD check failed"

okR :: Either TA.TensorADError a -> a
okR (Right x) = x
okR (Left e) = panic ("unexpected TensorAD error: " <> TA.formatError e)

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

mkT :: [Int] -> [Double] -> T.Tensor Double
mkT ds xs = okR (TA.tensorFromList ds xs)

close :: Double -> Double -> Bool
close a b = abs (a - b) <= 1.0e-11 * (1.0 + abs a + abs b)

closeList :: [Double] -> [Double] -> Bool
closeList xs ys =
  let go as bs =
        case as of
          [] -> case bs of { [] -> True; _ -> False }
          (a:as1) -> case bs of
            [] -> False
            (b:bs1) -> close a b && go as1 bs1
  in go xs ys

closeTensor :: T.Tensor Double -> T.Tensor Double -> Bool
closeTensor a b = T.shape a == T.shape b && closeList (T.values a) (T.values b)

closeTensors :: [T.Tensor Double] -> [T.Tensor Double] -> Bool
closeTensors xs ys =
  let go as bs =
        case as of
          [] -> case bs of { [] -> True; _ -> False }
          (a:as1) -> case bs of
            [] -> False
            (b:bs1) -> closeTensor a b && go as1 bs1
  in go xs ys

exactBitsTensor :: T.Tensor Double -> T.Tensor Double -> Bool
exactBitsTensor a b =
  T.shape a == T.shape b &&
  map f64ToBits (T.values a) == map f64ToBits (T.values b)

eqTensor :: T.Tensor Double -> T.Tensor Double -> Bool
eqTensor a b = T.shape a == T.shape b && T.values a == T.values b

eqTensors :: [T.Tensor Double] -> [T.Tensor Double] -> Bool
eqTensors xs ys =
  let go as bs =
        case as of
          [] -> case bs of { [] -> True; _ -> False }
          (a:as1) -> case bs of
            [] -> False
            (b:bs1) -> eqTensor a b && go as1 bs1
  in go xs ys

-- Deterministic seeded binary64 generator for adjointness trials.
lcgNext :: Int -> Int
lcgNext s = rem (s * 1103515245 + 12345) 2147483647

seededValues :: Int -> Int -> ([Double], Int)
seededValues seed0 n =
  let go i s acc =
        if i == n then (reverse acc, s)
        else let s1 = lcgNext s
                 -- Map to [-1.75, 1.75] with dyadic-friendly spacing.
                 v = fromIntegral (rem s1 3501 - 1750) / 1000.0
             in go (i + 1) s1 (v : acc)
  in go 0 seed0 []

seededTensors :: Int -> [[Int]] -> ([T.Tensor Double], Int)
seededTensors seed0 shapes =
  let go shs s acc =
        case shs of
          [] -> (reverse acc, s)
          (ds:rest) ->
            let n = foldl (*) 1 ds
                (vs, s1) = seededValues s n
            in go rest s1 (mkT ds vs : acc)
  in go shapes seed0 []

checkAdjointness :: TA.Graph -> [Int] -> Bool
checkAdjointness g seeds =
  let inSh = TA.graphInputShapes g
      outSh = TA.graphOutputShapes g
      trial s0 =
        let (xs, s1) = seededTensors s0 inSh
            (vs, s2) = seededTensors s1 inSh
            (ws, _)  = seededTensors s2 outSh
        in case (TA.jvp g xs vs, TA.vjp g xs ws) of
             (Right (p1, jv), Right (p2, jtw)) ->
               case (TA.tensorListDot jv ws, TA.tensorListDot vs jtw) of
                 (Right lhs, Right rhs) ->
                   closeTensors p1 p2 && close lhs rhs
                 _ -> False
             _ -> False
      go ss =
        case ss of
          [] -> True
          (s:rest) -> trial s && go rest
  in go seeds

buildSquaredErrorGraph :: TA.GraphBudget -> Int -> Int -> Int -> Either TA.TensorADError TA.Graph
buildSquaredErrorGraph budget m k n = do
  let b0 = TA.emptyBuilder budget
  (x, b1) <- TA.addInput [m, k] b0
  (w, b2) <- TA.addInput [k, n] b1
  (bias, b3) <- TA.addInput [n] b2
  (y, b4) <- TA.addInput [m, n] b3
  (xw, b5) <- TA.addMatMul x w b4
  (xwb, b6) <- TA.addAdd xw bias b5
  (diff, b7) <- TA.addSub xwb y b6
  (sq, b8) <- TA.addMul diff diff b7
  (loss, b9) <- TA.addSumAll sq b8
  TA.finishScalarGraph loss b9

main :: Effect [Console] ()
main = withRegion 33554432 $ do
  -- 1. Issue 29 canonical loss: sum((X @ W + b - Y)^2)
  let gLoss = okR (buildSquaredErrorGraph TA.defaultGraphBudget 2 2 1)
      xA = mkT [2, 2] [1, 2, 3, 4]
      wA = mkT [2, 1] [2, 1]
      bA = mkT [1] [1]
      yA = mkT [2, 1] [0, 0]
      (lossVal, gradsA) = okR (TA.valueGradient gLoss [xA, wA, bA, yA])
      (vjpOuts, vjpGrads) = okR (TA.vjp gLoss [xA, wA, bA, yA] [TA.scalarTensor 1.0])
  let lossPlan = TA.evalPlan gLoss
      yZero = okR (TA.zerosTensor [2, 1])
      oppositeZero = TA.scalarTensor (f64FromBits minBound)
  check (TA.graphBudget gLoss == TA.defaultGraphBudget &&
         TA.graphNodeShapes gLoss ==
           [[2, 2], [2, 1], [1], [2, 1], [2, 1], [2, 1], [2, 1], [2, 1], [2], []] &&
         TA.planPrimalSweeps lossPlan == 1 && TA.planForwardSweeps lossPlan == 0 &&
         TA.planReverseSweeps lossPlan == 0 &&
         TA.OpConst yZero == TA.OpConst yA &&
         not (TA.OpConst oppositeZero == TA.OpConst (TA.scalarTensor 0.0)) &&
         eqTensors (okR (TA.evalGraph gLoss [xA, wA, bA, yZero])) [TA.scalarTensor 146.0] &&
         isLeft (TA.evalGraph gLoss [xA, wA, bA]))
  check (lossVal == 146.0 &&
         eqTensors gradsA [mkT [2, 2] [20, 10, 44, 22], mkT [2, 1] [76, 108], mkT [1] [32], mkT [2, 1] [-10, -22]] &&
         eqTensors vjpOuts [TA.scalarTensor 146.0] && eqTensors vjpGrads gradsA)

  -- 2. Node count independence of matrix dimensions + reuse A -> B -> A
  let gBig1 = okR (buildSquaredErrorGraph TA.defaultGraphBudget 4 5 3)
      gBig2 = okR (buildSquaredErrorGraph TA.defaultGraphBudget 7 3 6)
      xB = mkT [2, 2] [-1.5, 0.25, 2.0, -3.0]
      wB = mkT [2, 1] [0.5, -1.25]
      bB = mkT [1] [2.5]
      yB = mkT [2, 1] [1.0, -2.0]
      (lossB, gradsB) = okR (TA.valueGradient gLoss [xB, wB, bB, yB])
      (lossA2, gradsA2) = okR (TA.valueGradient gLoss [xA, wA, bA, yA])
  check (TA.graphNodeCount gLoss == TA.graphNodeCount gBig1 &&
         TA.graphNodeCount gLoss == TA.graphNodeCount gBig2 &&
         lossB /= lossVal && not (eqTensors gradsB gradsA) &&
         f64ToBits lossA2 == f64ToBits lossVal &&
         and (zipWith exactBitsTensor gradsA2 gradsA))

  -- 3. Scalar Numeric.AutoDiff oracle checks:
  --    (a) shared x*x, aliased A@A, overlapping slices, multi-axis broadcast, 3D permute, non-square matmul
  let gAlias = okR $ do
        let b0 = TA.emptyBuilder TA.defaultGraphBudget
        (a, b1) <- TA.addInput [2, 2] b0
        (aa, b2) <- TA.addMatMul a a b1
        (sq, b3) <- TA.addMul a a b2
        (sm, b4) <- TA.addAdd aa sq b3
        (out, b5) <- TA.addSumAll sm b4
        TA.finishScalarGraph out b5
      aVals = [1.5, -2.0, 0.5, 3.0]
      (alVal, [alGrad]) = okR (TA.valueGradient gAlias [mkT [2, 2] aVals])
      oracleAlias xs =
        let a00 = xs !! 0; a01 = xs !! 1; a10 = xs !! 2; a11 = xs !! 3
            c00 = a00*a00 + a01*a10
            c01 = a00*a01 + a01*a11
            c10 = a10*a00 + a11*a10
            c11 = a10*a01 + a11*a11
        in (c00 + a00*a00) + (c01 + a01*a01) + (c10 + a10*a10) + (c11 + a11*a11)
      alOracleGrad = A.gradient oracleAlias aVals
      A.Dual alOracleVal _ = oracleAlias (map A.constant aVals)
  check (close alVal alOracleVal && closeList (T.values alGrad) alOracleGrad)

  --    (b) overlapping slices & non-square product & 3D non-involutive permute [2,0,1]
  let gSlice = okR $ do
        let b0 = TA.emptyBuilder TA.defaultGraphBudget
        (x, b1) <- TA.addInput [2, 3] b0
        (s1, b2) <- TA.addSlice [0, 0] [2, 2] x b1
        (s2, b3) <- TA.addSlice [0, 1] [2, 2] x b2
        (p, b4) <- TA.addMul s1 s2 b3
        (sm, b5) <- TA.addAdd s1 p b4
        (loss, b6) <- TA.addSumAll sm b5
        TA.finishScalarGraph loss b6
      sVals = [1.0, 2.0, 3.0, 4.0, 5.0, 6.0]
      (slVal, [slGrad]) = okR (TA.valueGradient gSlice [mkT [2, 3] sVals])
      oracleSlice xs =
        let x00 = xs !! 0; x01 = xs !! 1; x02 = xs !! 2
            x10 = xs !! 3; x11 = xs !! 4; x12 = xs !! 5
        in (x00 + x00*x01) + (x01 + x01*x02) + (x10 + x10*x11) + (x11 + x11*x12)
      slOracleGrad = A.gradient oracleSlice sVals
      A.Dual slOracleVal _ = oracleSlice (map A.constant sVals)
  check (close slVal slOracleVal && closeList (T.values slGrad) slOracleGrad)

  --    (c) multiple broadcast axes + 3D permute [2,0,1] + reshape + sumAxis vs Numeric.AutoDiff
  let gBcast = okR $ do
        let b0 = TA.emptyBuilder TA.defaultGraphBudget
        (a, b1) <- TA.addInput [2, 1, 2] b0
        (b, b2) <- TA.addInput [1, 3, 1] b1
        (c, b3) <- TA.addInput [2] b2
        (ab, b4) <- TA.addMul a b b3
        (abc, b5) <- TA.addAdd ab c b4
        (pm, b6) <- TA.addPermute [2, 0, 1] abc b5  -- shape [2, 2, 3]
        (rs, b7) <- TA.addReshape [4, 3] pm b6
        (w, b8) <- TA.addConst (mkT [3, 2] [0.5, -1.0, 2.0, 0.25, -0.5, 1.5]) b7
        (mm, b9) <- TA.addMatMul rs w b8           -- shape [4, 2]
        (r0, b10) <- TA.addSumAxis 0 mm b9         -- shape [2]
        (r1, b11) <- TA.addSumAxis 0 r0 b10        -- shape []
        TA.finishScalarGraph r1 b11
      bcA = [1.0, -2.0, 0.5, 3.0]
      bcB = [2.0, -1.0, 0.25]
      bcC = [0.75, -0.5]
      (bcVal, [gBcA, gBcB, gBcC]) = okR (TA.valueGradient gBcast [mkT [2, 1, 2] bcA, mkT [1, 3, 1] bcB, mkT [2] bcC])
      oracleBcast flat =
        let aAt i k = flat !! (i * 2 + k)
            bAt j = flat !! (4 + j)
            cAt k = flat !! (7 + k)
            -- pm[k, i, j] = a[i,0,k]*b[0,j,0] + c[k]; rs has row (2*k+i), col j
            -- sum_rows (rs @ w) = sum_{k,i,j} pm[k,i,j] * (w[j,0] + w[j,1])
            wSum j = if j == 0 then 0.5 + (-1.0) else if j == 1 then 2.0 + 0.25 else (-0.5) + 1.5
            term k i j = (aAt i k * bAt j + cAt k) * A.constant (wSum j)
        in foldl (+) (A.constant 0.0)
             [term k i j | k <- [0..1], i <- [0..1], j <- [0..2]]
      bcFlat = bcA ++ bcB ++ bcC
      bcOracleGrad = A.gradient oracleBcast bcFlat
      A.Dual bcOracleVal _ = oracleBcast (map A.constant bcFlat)
  check (close bcVal bcOracleVal &&
         closeList (T.values gBcA ++ T.values gBcB ++ T.values gBcC) bcOracleGrad)

  -- 4. Rank-0 scalars, zero extents, empty reductions, empty matmuls, empty slices, signed zero
  let gScalar = okR $ do
        let b0 = TA.emptyBuilder TA.defaultGraphBudget
        (s, b1) <- TA.addInput [] b0
        (p, b2) <- TA.addPermute [] s b1
        (sl, b3) <- TA.addSlice [] [] p b2
        (negZ, b4) <- TA.addConst (TA.scalarTensor (-0.0)) b3
        (m, b5) <- TA.addMul sl sl b4
        (o, b6) <- TA.addAdd m negZ b5
        TA.finishScalarGraph o b6
      (scVal, [scGrad]) = okR (TA.valueGradient gScalar [TA.scalarTensor 3.5])
      gZeroRed = okR $ do
        let b0 = TA.emptyBuilder TA.defaultGraphBudget
        (a, b1) <- TA.addInput [2, 0] b0
        (r, b2) <- TA.addSumAxis 1 a b1    -- shape [2], all zeros
        (s, b3) <- TA.addSumAxis 0 r b2    -- shape [], 0.0
        TA.finishScalarGraph s b3
      (zrVal, [zrGrad]) = okR (TA.valueGradient gZeroRed [mkT [2, 0] []])
      gEmptyMM = okR $ do
        let b0 = TA.emptyBuilder TA.defaultGraphBudget
        (a, b1) <- TA.addInput [0, 3] b0
        (b, b2) <- TA.addInput [3, 2] b1
        (c, b3) <- TA.addMatMul a b b2     -- shape [0, 2]
        (s, b4) <- TA.addSumAll c b3       -- shape [], 0.0
        TA.finishScalarGraph s b4
      (emVal, [emGA, emGB]) = okR (TA.valueGradient gEmptyMM [mkT [0, 3] [], mkT [3, 2] [1, 2, 3, 4, 5, 6]])
      gEmptyInner = okR $ do
        let b0 = TA.emptyBuilder TA.defaultGraphBudget
        (a, b1) <- TA.addInput [2, 0] b0
        (b, b2) <- TA.addInput [0, 3] b1
        (c, b3) <- TA.addMatMul a b b2     -- shape [2, 3], all zeros
        (s, b4) <- TA.addSumAll c b3       -- shape [], 0.0
        TA.finishScalarGraph s b4
      (eiVal, [eiGA, eiGB]) = okR (TA.valueGradient gEmptyInner [mkT [2, 0] [], mkT [0, 3] []])
      gEmptyBcast = okR $ do
        let b0 = TA.emptyBuilder TA.defaultGraphBudget
        (a, b1) <- TA.addInput [1, 3] b0
        (b, b2) <- TA.addInput [0, 3] b1
        (c, b3) <- TA.addAdd a b b2        -- shape [0, 3]
        (sl, b4) <- TA.addSlice [0, 1] [0, 2] c b3
        (rs, b5) <- TA.addReshape [0, 4] sl b4
        TA.finishGraph [rs] b5
      ([ebOut], [ebGA, ebGB]) = okR (TA.vjp gEmptyBcast [mkT [1, 3] [1, 2, 3], mkT [0, 3] []] [mkT [0, 4] []])
      gNegZero = okR (TA.compileGraph TA.defaultGraphBudget [] [TA.OpConst (TA.scalarTensor (-0.0))] [0])
      ([nzOut], [nzTan]) = okR (TA.jvp gNegZero [] [])
  check (scVal == 12.25 && eqTensor scGrad (TA.scalarTensor 7.0) &&
         zrVal == 0.0 && T.shape zrGrad == [2, 0] && null (T.values zrGrad) &&
         emVal == 0.0 && T.shape emGA == [0, 3] && eqTensor emGB (mkT [3, 2] [0, 0, 0, 0, 0, 0]) &&
         eiVal == 0.0 && T.shape eiGA == [2, 0] && T.shape eiGB == [0, 3] &&
         T.shape ebOut == [0, 4] && eqTensor ebGA (mkT [1, 3] [0, 0, 0]) && T.shape ebGB == [0, 3] &&
         isNegativeZero (head (T.values nzOut)) && eqTensor nzTan (TA.scalarTensor 0.0))

  -- 5. Issue 30 canonical multi-output F(x, y) = (x*y, x*x + y) at (2, 3)
  let gF = okR $ do
        let b0 = TA.emptyBuilder TA.defaultGraphBudget
        (x, b1) <- TA.addInput [] b0
        (y, b2) <- TA.addInput [] b1
        (xy, b3) <- TA.addMul x y b2
        (xx, b4) <- TA.addMul x x b3
        (xxy, b5) <- TA.addAdd xx y b4
        TA.finishGraph [xy, xxy] b5
      (fPrim1, fJv) = okR (TA.jvp gF [TA.scalarTensor 2, TA.scalarTensor 3] [TA.scalarTensor 1, TA.scalarTensor (-2)])
      (fPrim2, fJtw) = okR (TA.vjp gF [TA.scalarTensor 2, TA.scalarTensor 3] [TA.scalarTensor 2, TA.scalarTensor (-1)])
      -- Independent explicit Jacobian oracle from Numeric.AutoDiff
      Just jacF = A.jacobian (\xs -> let x = head xs; y = last xs in [x*y, x*x + y]) [2, 3]
  check (eqTensors fPrim1 [TA.scalarTensor 6, TA.scalarTensor 7] &&
         eqTensors fPrim2 [TA.scalarTensor 6, TA.scalarTensor 7] &&
         eqTensors fJv [TA.scalarTensor (-1), TA.scalarTensor 2] &&
         eqTensors fJtw [TA.scalarTensor 2, TA.scalarTensor 3] &&
         jacF == [[3, 2], [4, 1]])

  -- 6. Issue 30 adjointness dot(Jv, w) == dot(v, J^T w) for EVERY op + compositions
  --    Recorded seeds: [101, 202, 303, 404], tolerance 1e-11*(1+|lhs|+|rhs|)
  let seeds = [101, 202, 303, 404]
      gOpsAdd = okR (TA.compileGraph TA.defaultGraphBudget [[2, 1, 3], [4, 3]] [TA.OpInput 0, TA.OpInput 1, TA.OpAdd 0 1] [2])
      gOpsSub = okR (TA.compileGraph TA.defaultGraphBudget [[2, 4, 1], [4, 3]] [TA.OpInput 0, TA.OpInput 1, TA.OpSub 0 1] [2])
      gOpsMul = okR (TA.compileGraph TA.defaultGraphBudget [[2, 1, 3], [1, 4, 3]] [TA.OpInput 0, TA.OpInput 1, TA.OpMul 0 1] [2])
      gOpsNeg = okR (TA.compileGraph TA.defaultGraphBudget [[2, 3]] [TA.OpInput 0, TA.OpNeg 0] [1])
      gOpsReshape = okR (TA.compileGraph TA.defaultGraphBudget [[2, 3]] [TA.OpInput 0, TA.OpReshape [3, 2] 0] [1])
      gOpsPerm = okR (TA.compileGraph TA.defaultGraphBudget [[2, 3, 4]] [TA.OpInput 0, TA.OpPermute [2, 0, 1] 0] [1])
      gOpsSlice = okR (TA.compileGraph TA.defaultGraphBudget [[3, 4]] [TA.OpInput 0, TA.OpSlice [1, 1] [2, 2] 0, TA.OpSlice [0, 1] [2, 2] 0] [1, 2])
      gOpsSum = okR (TA.compileGraph TA.defaultGraphBudget [[2, 3, 4]] [TA.OpInput 0, TA.OpSumAxis 1 0, TA.OpSumAxis 0 0] [1, 2])
      gOpsMM = okR (TA.compileGraph TA.defaultGraphBudget [[3, 4], [4, 2]] [TA.OpInput 0, TA.OpInput 1, TA.OpMatMul 0 1] [2])
      gCompose = okR $ do
        let b0 = TA.emptyBuilder TA.defaultGraphBudget
        (x, b1) <- TA.addInput [3, 4] b0
        (w, b2) <- TA.addInput [4, 2] b1
        (bias, b3) <- TA.addInput [2] b2
        (z, b4) <- TA.addInput [2, 3, 2] b3
        (mm, b5) <- TA.addMatMul x w b4         -- [3, 2]
        (lin, b6) <- TA.addAdd mm bias b5       -- [3, 2]
        (sl1, b7) <- TA.addSlice [0, 0] [2, 2] lin b6
        (sl2, b8) <- TA.addSlice [1, 0] [2, 2] lin b7
        (ov, b9) <- TA.addMul sl1 sl2 b8        -- [2, 2]
        (zp, b10) <- TA.addPermute [2, 0, 1] z b9  -- [2, 2, 3]
        (zs, b11) <- TA.addSumAxis 2 zp b10        -- [2, 2]
        (comb, b12) <- TA.addSub ov zs b11         -- [2, 2]
        (negC, b13) <- TA.addNeg comb b12          -- [2, 2]
        (flat, b14) <- TA.addReshape [4] negC b13  -- [4]
        (tot, b15) <- TA.addSumAll comb b14        -- []
        TA.finishGraph [flat, lin, tot] b15
  check (checkAdjointness gOpsAdd seeds && checkAdjointness gOpsSub seeds &&
         checkAdjointness gOpsMul seeds && checkAdjointness gOpsNeg seeds &&
         checkAdjointness gOpsReshape seeds && checkAdjointness gOpsPerm seeds &&
         checkAdjointness gOpsSlice seeds && checkAdjointness gOpsSum seeds &&
         checkAdjointness gOpsMM seeds && checkAdjointness gCompose seeds)

  -- 7. Repeated outputs, unused inputs, zero seeds, consecutive evaluations
  let gRepUnused = okR $ do
        let b0 = TA.emptyBuilder TA.defaultGraphBudget
        (x, b1) <- TA.addInput [2] b0
        (_, b2) <- TA.declareInput [2, 3] b1     -- declared-only unused input 1
        (_, b3) <- TA.addInput [3] b2            -- disconnected OpInput unused input 2
        (y, b4) <- TA.addMul x x b3
        TA.finishGraph [y, y, x] b4              -- repeated output y!
      ruX = mkT [2] [3.0, -4.0]
      ruU1 = mkT [2, 3] [1, 2, 3, 4, 5, 6]
      ruU2 = mkT [3] [7, 8, 9]
      ruW1 = [mkT [2] [1.0, 2.0], mkT [2] [3.0, 4.0], mkT [2] [5.0, 6.0]]
      ruW2 = [mkT [2] [0.0, 0.0], mkT [2] [0.0, 0.0], mkT [2] [0.0, 0.0]]
      (ruP1, ruG1) = okR (TA.vjp gRepUnused [ruX, ruU1, ruU2] ruW1)
      (_, ruGZero) = okR (TA.vjp gRepUnused [ruX, ruU1, ruU2] ruW2)
      (_, ruG1Again) = okR (TA.vjp gRepUnused [ruX, ruU1, ruU2] ruW1)
      (_, ruJvZero) = okR (TA.jvp gRepUnused [ruX, ruU1, ruU2] [mkT [2] [0, 0], mkT [2, 3] [0, 0, 0, 0, 0, 0], mkT [3] [0, 0, 0]])
      -- d/dx (w0*(x^2) + w1*(x^2) + w2*x) = 2*(w0+w1)*x + w2
      -- idx 0: 2*(1+3)*3 + 5 = 29; idx 1: 2*(2+4)*(-4) + 6 = -42
  check (eqTensors ruP1 [mkT [2] [9, 16], mkT [2] [9, 16], mkT [2] [3, -4]] &&
         eqTensors ruG1 [mkT [2] [29, -42], mkT [2, 3] [0, 0, 0, 0, 0, 0], mkT [3] [0, 0, 0]] &&
         eqTensors ruGZero [mkT [2] [0, 0], mkT [2, 3] [0, 0, 0, 0, 0, 0], mkT [3] [0, 0, 0]] &&
         eqTensors ruG1Again ruG1 &&
         eqTensors ruJvZero [mkT [2] [0, 0], mkT [2] [0, 0], mkT [2] [0, 0]] &&
         checkAdjointness gRepUnused [505, 606])

  -- 8. Negative tests: invalid ops/shapes/refs/overflows/budgets/seeds/non-finite
  let defB = TA.defaultGraphBudget
      badAxis1 = TA.compileGraph defB [[2, 3]] [TA.OpInput 0, TA.OpSumAxis (-1) 0] [1]
      badAxis2 = TA.compileGraph defB [[2, 3]] [TA.OpInput 0, TA.OpSumAxis 2 0] [1]
      badAxis0 = TA.compileGraph defB [[]] [TA.OpInput 0, TA.OpSumAxis 0 0] [1]
      badBcast1 = TA.compileGraph defB [[2, 3], [4, 3]] [TA.OpInput 0, TA.OpInput 1, TA.OpAdd 0 1] [2]
      badBcast0 = TA.compileGraph defB [[0, 3], [2, 3]] [TA.OpInput 0, TA.OpInput 1, TA.OpMul 0 1] [2]
      badReshape = TA.compileGraph defB [[2, 3]] [TA.OpInput 0, TA.OpReshape [5] 0] [1]
      badPermDup = TA.compileGraph defB [[2, 3]] [TA.OpInput 0, TA.OpPermute [1, 1] 0] [1]
      badPermOob = TA.compileGraph defB [[2, 3]] [TA.OpInput 0, TA.OpPermute [0, 2] 0] [1]
      badSlice = TA.compileGraph defB [[2, 3]] [TA.OpInput 0, TA.OpSlice [1, 2] [2, 1] 0] [1]
      badMMRank = TA.compileGraph defB [[3], [3, 2]] [TA.OpInput 0, TA.OpInput 1, TA.OpMatMul 0 1] [2]
      badMMInner = TA.compileGraph defB [[2, 3], [4, 2]] [TA.OpInput 0, TA.OpInput 1, TA.OpMatMul 0 1] [2]
      badOverflow1 = TA.compileGraph defB [[maxBound, 2]] [TA.OpInput 0] [0]
      badOverflow2 = TA.compileGraph defB [[1152921504606846976]] [TA.OpInput 0] [0]
      badNegShape = TA.compileGraph defB [[2, -1]] [TA.OpInput 0] [0]
      badInRef = TA.compileGraph defB [[2]] [TA.OpInput 1] [0]
      badNodeRefSelf = TA.compileGraph defB [[2]] [TA.OpAdd 0 0] [0]
      badNodeRefFwd = TA.compileGraph defB [[2]] [TA.OpInput 0, TA.OpAdd 0 2] [1]
      badOutRef = TA.compileGraph defB [[2]] [TA.OpInput 0] [1]
      -- Exact node budget boundary
      exactNodeB = defB { TA.maxGraphNodes = 3 }
      shortNodeB = defB { TA.maxGraphNodes = 2 }
      okNodeB = TA.compileGraph exactNodeB [[2], [2]] [TA.OpInput 0, TA.OpInput 1, TA.OpAdd 0 1] [2]
      failNodeB = TA.compileGraph shortNodeB [[2], [2]] [TA.OpInput 0, TA.OpInput 1, TA.OpAdd 0 1] [2]
      -- Storage budget boundary (single tensor & total)
      smallStoreB = defB { TA.maxTensorBytes = 16 }
      failStore1 = TA.compileGraph smallStoreB [[3]] [TA.OpInput 0] [0]
      smallTotB = defB { TA.maxTotalBytes = 32 }
      failStoreTot = TA.compileGraph smallTotB [[2], [2]] [TA.OpInput 0, TA.OpInput 1, TA.OpAdd 0 1] [2]
      badBudget = TA.compileGraph (defB { TA.maxGraphNodes = -1 }) [[1]] [TA.OpInput 0] [0]
      badNonScalar = TA.compileScalarGraph defB [[2]] [TA.OpInput 0] 0
      badConstNaN = TA.compileGraph defB [] [TA.OpConst (TA.scalarTensor (0.0 / 0.0))] [0]
      isErr e res = case res of { Left x -> x == e; Right _ -> False }
  check (isErr (TA.InvalidAxis 1 (-1) 2) badAxis1 &&
         isErr (TA.InvalidAxis 1 2 2) badAxis2 &&
         isErr (TA.InvalidAxis 1 0 0) badAxis0 &&
         isErr (TA.IncompatibleBroadcast 2 [2, 3] [4, 3]) badBcast1 &&
         isErr (TA.IncompatibleBroadcast 2 [0, 3] [2, 3]) badBcast0 &&
         isErr (TA.InvalidReshape 1 [2, 3] [5]) badReshape &&
         isErr (TA.InvalidPermutation 1 [1, 1] 2) badPermDup &&
         isErr (TA.InvalidPermutation 1 [0, 2] 2) badPermOob &&
         isErr (TA.InvalidSlice 1 [2, 3] [1, 2] [2, 1]) badSlice &&
         isErr (TA.InvalidMatMulRank 2 [3] [3, 2]) badMMRank &&
         isErr (TA.InvalidMatMulInner 2 [2, 3] [4, 2]) badMMInner &&
         isLeft badOverflow1 && isLeft badOverflow2 && isLeft badNegShape &&
         isErr (TA.InvalidInputRef 0 1 1) badInRef &&
         isErr (TA.InvalidNodeRef 0 0 0) badNodeRefSelf &&
         isErr (TA.InvalidNodeRef 1 2 1) badNodeRefFwd &&
         isErr (TA.InvalidOutputRef 0 1 1) badOutRef &&
         not (isLeft okNodeB) && isErr (TA.NodeBudgetExceeded 2 3) failNodeB &&
         isLeft failStore1 && isLeft failStoreTot && isLeft badBudget &&
         isErr (TA.NonScalarOutput 0 [2]) badNonScalar &&
         isErr (TA.NonFiniteConstant 0 0) badConstNaN)

  -- 9. Runtime validation: wrong counts, wrong rank, equal-sized wrong shape, non-finite inputs & overflows
  let gMat = okR (TA.compileGraph defB [[2, 3]] [TA.OpInput 0, TA.OpMul 0 0] [1])
      t23 = mkT [2, 3] [1, 2, 3, 4, 5, 6]
      t32 = mkT [3, 2] [1, 2, 3, 4, 5, 6]
      t6  = mkT [6] [1, 2, 3, 4, 5, 6]
      tBig = mkT [2, 3] [1.0e200, 1, 1, 1, 1, 1]
      tHugeSeed = mkT [2, 3] [1.0e308, 1, 1, 1, 1, 1]
      tNaN = mkT [2, 3] [1, 0.0 / 0.0, 3, 4, 5, 6]
      tInf = mkT [2, 3] [1, 1.0 / 0.0, 3, 4, 5, 6]
  check (isErr (TA.WrongInputCount 1 0) (TA.jvp gMat [] [t23]) &&
         isErr (TA.WrongSeedCount "tangent" 1 0) (TA.jvp gMat [t23] []) &&
         isErr (TA.WrongSeedCount "cotangent" 1 2) (TA.vjp gMat [t23] [t23, t23]) &&
         isErr (TA.InputShapeMismatch 0 [2, 3] [3, 2]) (TA.jvp gMat [t32] [t23]) &&
         isErr (TA.SeedShapeMismatch "tangent" 0 [2, 3] [3, 2]) (TA.jvp gMat [t23] [t32]) &&
         isErr (TA.SeedShapeMismatch "tangent" 0 [2, 3] [6]) (TA.jvp gMat [t23] [t6]) &&
         isErr (TA.SeedShapeMismatch "cotangent" 0 [2, 3] [3, 2]) (TA.vjp gMat [t23] [t32]) &&
         isErr (TA.SeedShapeMismatch "cotangent" 0 [] [1])
           (TA.vjp gF [TA.scalarTensor 2, TA.scalarTensor 3] [mkT [1] [1], TA.scalarTensor 1]) &&
         isErr (TA.NonFiniteInput "primal" 0 1) (TA.jvp gMat [tNaN] [t23]) &&
         isErr (TA.NonFiniteInput "tangent" 0 1) (TA.jvp gMat [t23] [tInf]) &&
         isErr (TA.NonFiniteInput "cotangent" 0 1) (TA.vjp gMat [t23] [tNaN]) &&
         isErr (TA.NonFiniteValue 1 0) (TA.jvp gMat [tBig] [t23]) &&
         isErr (TA.NonFiniteDerivative "tangent" 1 0) (TA.jvp gMat [t23] [tHugeSeed]) &&
         isErr (TA.NonFiniteDerivative "adjoint" 0 0) (TA.vjp gMat [t23] [tHugeSeed]) &&
         isErr (TA.NonScalarOutput 0 [2, 3]) (TA.valueGradient gMat [t23]))

  -- 10. Issue 30 large elementwise map: sweep counting & linear scratch (no O(in * out) buffer)
  --     N = 8192 => dense Jacobian would need 8192*8192*8 = 536,870,912 bytes (512 MiB),
  --     far exceeding our 32 MiB region!
  let nLarge = 8192
      gLarge = okR $ do
        let b0 = TA.emptyBuilder defB
        (x, b1) <- TA.addInput [nLarge] b0
        (xx, b2) <- TA.addMul x x b1
        (y, b3) <- TA.addAdd xx x b2
        TA.finishGraph [y] b3
      pJvp = TA.jvpPlan gLarge
      pVjp = TA.vjpPlan gLarge
      denseJacBytes = nLarge * nLarge * 8
      (xsL, sL1) = seededTensors 777 [[nLarge]]
      (vsL, sL2) = seededTensors sL1 [[nLarge]]
      (wsL, _)   = seededTensors sL2 [[nLarge]]
      ([yJ], [jvL], stJ) = okR (TA.jvpWithStats gLarge xsL vsL)
      ([yV], [jtwL], stV) = okR (TA.vjpWithStats gLarge xsL wsL)
      d1 = okR (TA.tensorDot jvL (head wsL))
      d2 = okR (TA.tensorDot (head vsL) jtwL)
      x0 = head (T.values (head xsL))
      v0 = head (T.values (head vsL))
      w0 = head (T.values (head wsL))
  check (TA.planNodeCount pJvp == 3 &&
         TA.planInputElements pJvp == nLarge && TA.planOutputElements pJvp == nLarge &&
         TA.planForwardSweeps pJvp == 1 && TA.planReverseSweeps pJvp == 0 &&
         TA.planScratchBytes pJvp < 1000000 && TA.planScratchBytes pJvp * 500 < denseJacBytes &&
         TA.planPrimalSweeps pVjp == 1 && TA.planReverseSweeps pVjp == 1 &&
         TA.planScratchBytes pVjp < 1000000 && TA.planScratchBytes pVjp * 500 < denseJacBytes &&
         TA.statForwardSweeps stJ == 1 && TA.statReverseSweeps stJ == 0 &&
         TA.statAllocatedBytes stJ < 1000000 &&
         TA.statForwardSweeps stV == 1 && TA.statReverseSweeps stV == 1 &&
         TA.statAllocatedBytes stV < 1000000 &&
         closeTensor yJ yV && close d1 d2 &&
         close (head (T.values jvL)) ((2.0 * x0 + 1.0) * v0) &&
         close (head (T.values jtwL)) ((2.0 * x0 + 1.0) * w0))
