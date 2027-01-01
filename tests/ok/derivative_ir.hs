module Main where

import qualified Data.Tensor as T
import qualified Numeric.AutoDiff as A
import qualified Numeric.DerivativeIR as IR
import qualified Numeric.Reverse as R
import qualified Numeric.TensorAD as TA

check :: Bool -> Effect [Console] ()
check b = if b then printInt 1 else panic "derivative IR check failed"

okIR :: Either IR.IRError a -> a
okIR (Right x) = x
okIR (Left e) = panic ("unexpected IR error: " <> IR.formatIRError e)

okTA :: Either TA.TensorADError a -> a
okTA (Right x) = x
okTA (Left e) = panic ("unexpected TensorAD error: " <> TA.formatError e)

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

isIRErr :: IR.IRError -> Either IR.IRError a -> Bool
isIRErr expected res =
  case res of
    Left e -> e == expected
    Right _ -> False

mkT :: [Int] -> [Double] -> T.Tensor Double
mkT ds xs = okTA (TA.tensorFromList ds xs)

close :: Double -> Double -> Bool
close a b = abs (a - b) <= 1.0e-10 * (1.0 + abs a + abs b)

relClose :: Double -> Double -> Bool
relClose a b = abs (a / b - 1.0) < 1.0e-11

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

strContains :: Str -> Str -> Bool
strContains hay needle =
  let hn = strLen hay
      nn = strLen needle
      matchAt i j =
        if j == nn then True
        else if strAt hay (i + j) == strAt needle j then matchAt i (j + 1)
        else False
      scan i =
        if i + nn > hn then False
        else if matchAt i 0 then True
        else scan (i + 1)
  in if nn == 0 then True else scan 0

buildSquareChainNodes :: Int -> [R.Node]
buildSquareChainNodes steps =
  let go k acc =
        if k > steps then reverse acc
        else go (k + 1) (R.Mul (k - 1) (k - 1) : acc)
  in go 1 [R.Input 0]

buildMatMulChain :: Int -> TA.Graph
buildMatMulChain steps =
  let ops =
        let go k acc =
              if k > steps then reverse acc
              else go (k + 1) (TA.OpMatMul (k - 1) (k - 1) : acc)
        in go 1 [TA.OpInput 0]
  in okTA (TA.compileGraph TA.defaultGraphBudget [[2, 2]] ops [steps])

mixedNoAtan :: Floating a => a -> a
mixedNoAtan x =
  exp x + log x + sqrt x + sin x + cos x + tan x +
  sinh x + cosh x + tanh x + asinh x + acosh (x + 1) + atanh x +
  abs x + signum x + pi

main :: Effect [Console] ()
main = withRegion 33554432 $ do
  let defB = IR.defaultDerivBudget
      square = okIR (IR.buildScalarPrimalProgram defB 1 [R.Input 0, R.Mul 0 0] [1])
      negativeZero = TA.scalarTensor (f64FromBits minBound)
  check (IR.programKind square == IR.ProgPrimal &&
         IR.programPrimalInputShapes square == [[]] && null (IR.programSeedInputShapes square) &&
         map IR.irNodeId (IR.programNodes square) == [0, 1] &&
         IR.programPrimalOutputs square == [1] && null (IR.programDerivOutputs square) &&
         IR.programPrimalOutputShapes square == [[]] &&
         null (IR.programDerivOutputShapes square) &&
         IR.IRConst negativeZero == IR.IRConst negativeZero &&
         not (IR.IRConst negativeZero == IR.IRConst (TA.scalarTensor 0.0)) &&
         isLeft (IR.buildScalarPrimalProgram defB 1 [R.Input 0, R.Mul 0 1] [1]))

  -- 1. Issue 31 canonical scalar gradient program: f(x, y) = x*x*y + x
  --    Build ONCE, evaluate at (2, 3) and (1, 4) without rebuilding.
  let polyFn xs = let x = head xs; y = last xs in x * x * y + x
      pPoly = okIR (IR.compileScalarGrad defB 2 polyFn)
      pPoly2 = okIR (IR.compileScalarGrad defB 2 polyFn)
      dumpPoly = IR.dumpProgram pPoly
      (v1, g1) = okIR (IR.evalGradProgram pPoly [TA.scalarTensor 2, TA.scalarTensor 3])
      (v2, g2) = okIR (IR.evalGradProgram pPoly [TA.scalarTensor 1, TA.scalarTensor 4])
  check (v1 == 14.0 && eqTensors g1 [TA.scalarTensor 13, TA.scalarTensor 4] &&
         v2 == 5.0 && eqTensors g2 [TA.scalarTensor 9, TA.scalarTensor 1] &&
         dumpPoly == IR.dumpProgram pPoly2 &&
         strContains dumpPoly "fasths-deriv-ir v1\n" &&
         strContains dumpPoly "kind grad\n" &&
         strContains dumpPoly "fill f64(0x3ff0000000000000, 1.0)\n" &&
         strContains dumpPoly "primal_outputs [" &&
         strContains dumpPoly "deriv_outputs [" &&
         strContains dumpPoly "\nend\n")

  -- 2. Scalar JVP and VJP on F(x, y) = (x*y, x*x + y) with independent seed rebinding
  let vecFn xs = let x = head xs; y = last xs in [x * y, x * x + y]
      pVecJvp = okIR (IR.compileScalarJVP defB 2 vecFn)
      pVecVjp = okIR (IR.compileScalarVJP defB 2 vecFn)
      xy23 = [TA.scalarTensor 2, TA.scalarTensor 3]
      (jp1, jt1) = okIR (IR.evalJVPProgram pVecJvp xy23 [TA.scalarTensor 1, TA.scalarTensor (-2)])
      (jp2, jt2) = okIR (IR.evalJVPProgram pVecJvp xy23 [TA.scalarTensor 0, TA.scalarTensor 1])
      (jp3, jt3) = okIR (IR.evalJVPProgram pVecJvp [TA.scalarTensor 4, TA.scalarTensor (-1)] [TA.scalarTensor 1, TA.scalarTensor 2])
      (vp1, vg1) = okIR (IR.evalVJPProgram pVecVjp xy23 [TA.scalarTensor 2, TA.scalarTensor (-1)])
      (vp2, vg2) = okIR (IR.evalVJPProgram pVecVjp xy23 [TA.scalarTensor 0, TA.scalarTensor 1])
      (vp3, vg3) = okIR (IR.evalVJPProgram pVecVjp [TA.scalarTensor 4, TA.scalarTensor (-1)] [TA.scalarTensor 3, TA.scalarTensor 5])
      -- At (4, -1): F = (-4, 15), J = [[-1, 4], [8, 1]]
      -- J(1, 2) = (-1 + 8, 8 + 2) = (7, 10)
      -- J^T(3, 5) = (-3 + 40, 12 + 5) = (37, 17)
  check (IR.programSeedInputShapes pVecJvp == [[], []] &&
         IR.programDerivOutputShapes pVecJvp == [[], []] &&
         length (IR.programDerivOutputs pVecJvp) == 2 &&
         eqTensors jp1 [TA.scalarTensor 6, TA.scalarTensor 7] &&
         eqTensors jt1 [TA.scalarTensor (-1), TA.scalarTensor 2] &&
         eqTensors jp2 [TA.scalarTensor 6, TA.scalarTensor 7] &&
         eqTensors jt2 [TA.scalarTensor 2, TA.scalarTensor 1] &&
         eqTensors jp3 [TA.scalarTensor (-4), TA.scalarTensor 15] &&
         eqTensors jt3 [TA.scalarTensor 7, TA.scalarTensor 10] &&
         eqTensors vp1 [TA.scalarTensor 6, TA.scalarTensor 7] &&
         eqTensors vg1 [TA.scalarTensor 2, TA.scalarTensor 3] &&
         eqTensors vp2 [TA.scalarTensor 6, TA.scalarTensor 7] &&
         eqTensors vg2 [TA.scalarTensor 4, TA.scalarTensor 1] &&
         eqTensors vp3 [TA.scalarTensor (-4), TA.scalarTensor 15] &&
         eqTensors vg3 [TA.scalarTensor 37, TA.scalarTensor 17])

  -- 3. Scalar transcendental & rational ops compared to Numeric.AutoDiff + extreme domains + signed zero
  let pMixedG = okIR (IR.compileScalarGrad defB 1 (\xs -> mixedNoAtan (head xs)))
      pMixedJ = okIR (IR.compileScalarJVP defB 1 (\xs -> [mixedNoAtan (head xs)]))
      trialMixed x =
        let (pRef, dRef) = A.valueAndDerivative mixedNoAtan x
        in case (IR.evalGradProgram pMixedG [TA.scalarTensor x],
                 IR.evalJVPProgram pMixedJ [TA.scalarTensor x] [TA.scalarTensor 1.0]) of
             (Right (vg, [dg]), Right ([vj], [dj])) ->
               close vg pRef && close (head (T.values dg)) dRef &&
               close (head (T.values vj)) pRef && close (head (T.values dj)) dRef
             _ -> False
      pRat = okIR (IR.compileScalarGrad defB 2 (\xs -> (R.literal 3 - head xs) / last xs))
      (rv, rg) = okIR (IR.evalGradProgram pRat [TA.scalarTensor 1, TA.scalarTensor 2])
      -- Inverse trig & large-magnitude numerical stability
      pAsin = okIR (IR.buildScalarGradProgram defB 1 [R.Input 0, R.Asin 0] 1)
      pAcos = okIR (IR.buildScalarGradProgram defB 1 [R.Input 0, R.Acos 0] 1)
      pAtan = okIR (IR.buildScalarGradProgram defB 1 [R.Input 0, R.Atan 0] 1)
      pTanh = okIR (IR.buildScalarGradProgram defB 1 [R.Input 0, R.Tanh 0] 1)
      pAsinh = okIR (IR.buildScalarGradProgram defB 1 [R.Input 0, R.Asinh 0] 1)
      pAcosh = okIR (IR.buildScalarGradProgram defB 1 [R.Input 0, R.Acosh 0] 1)
      (asV, [asG]) = okIR (IR.evalGradProgram pAsin [TA.scalarTensor 0.5])
      (acV, [acG]) = okIR (IR.evalGradProgram pAcos [TA.scalarTensor (-0.3)])
      (atV, [atG]) = okIR (IR.evalGradProgram pAtan [TA.scalarTensor 1.0e155])
      (_, [thG])   = okIR (IR.evalGradProgram pTanh [TA.scalarTensor 25.0])
      (_, [ashG])  = okIR (IR.evalGradProgram pAsinh [TA.scalarTensor 1.0e200])
      (_, [achG])  = okIR (IR.evalGradProgram pAcosh [TA.scalarTensor 1.0e200])
      -- Exact binary64 signed-zero constant preservation
      pNegZ = okIR (IR.compileScalarGrad defB 0 (\_ -> R.literal (-0.0) - R.literal 0.0))
      (nzV, nzGs) = okIR (IR.evalGradProgram pNegZ [])
      dumpNegZ = IR.dumpProgram pNegZ
  check (all trialMixed [0.125, 0.25, 0.5, 0.75] &&
         rv == 1.0 && eqTensors rg [TA.scalarTensor (-0.5), TA.scalarTensor (-0.5)] &&
         close asV (pi / 6.0) && close (head (T.values asG)) (1.0 / sqrt 0.75) &&
         close (cos acV) (-0.3) && close acV 1.8754889808102941 && close (head (T.values acG)) ((-1.0) / sqrt 0.91) &&
         close atV (pi / 2.0) && relClose (head (T.values atG)) 1.0e-310 &&
         relClose (head (T.values thG)) (4.0 * exp (-50.0)) &&
         relClose (head (T.values ashG)) 1.0e-200 &&
         relClose (head (T.values achG)) 1.0e-200 &&
         isNegativeZero nzV && null nzGs &&
         strContains dumpNegZ "0x8000000000000000" &&
         strContains dumpNegZ "0x0000000000000000")

  -- 4. Tensor IR programs compared with direct Numeric.TensorAD evaluators
  --    (a) Squared error loss sum((X @ W + b - Y)^2)
  let gLoss = okTA $ do
        let b0 = TA.emptyBuilder TA.defaultGraphBudget
        (x, b1) <- TA.addInput [2, 2] b0
        (w, b2) <- TA.addInput [2, 1] b1
        (bias, b3) <- TA.addInput [1] b2
        (y, b4) <- TA.addInput [2, 1] b3
        (xw, b5) <- TA.addMatMul x w b4
        (xwb, b6) <- TA.addAdd xw bias b5
        (diff, b7) <- TA.addSub xwb y b6
        (sq, b8) <- TA.addMul diff diff b7
        (loss, b9) <- TA.addSumAll sq b8
        TA.finishScalarGraph loss b9
      irLossGrad = okIR (IR.buildGradProgram defB gLoss)
      irLossVjp = okIR (IR.buildVJPProgram defB gLoss)
      irLossJvp = okIR (IR.buildJVPProgram defB gLoss)
      irLossPrim = okIR (IR.buildPrimalProgram defB gLoss)
      dumpLossGrad = IR.dumpProgram irLossGrad
      ins1 = [mkT [2, 2] [1, 2, 3, 4], mkT [2, 1] [2, 1], mkT [1] [1], mkT [2, 1] [0, 0]]
      ins2 = [mkT [2, 2] [-1, 0.5, 2, -1.5], mkT [2, 1] [1.5, -0.5], mkT [1] [0.25], mkT [2, 1] [0.5, -1]]
      tan1 = [mkT [2, 2] [0.25, -0.5, 1.0, 0.75], mkT [2, 1] [-0.25, 0.5], mkT [1] [1.5], mkT [2, 1] [-1.0, 0.25]]
      (dirL1, dirG1) = okTA (TA.valueGradient gLoss ins1)
      (irL1, irG1) = okIR (IR.evalGradProgram irLossGrad ins1)
      (dirL2, dirG2) = okTA (TA.valueGradient gLoss ins2)
      (irL2, irG2) = okIR (IR.evalGradProgram irLossGrad ins2)
      (dirVP, dirVG) = okTA (TA.vjp gLoss ins2 [TA.scalarTensor 2.5])
      (irVP, irVG) = okIR (IR.evalVJPProgram irLossVjp ins2 [TA.scalarTensor 2.5])
      (dirJP, dirJT) = okTA (TA.jvp gLoss ins1 tan1)
      (irJP, irJT) = okIR (IR.evalJVPProgram irLossJvp ins1 tan1)
      (irPrimOut, irPrimDeriv) = okIR (IR.evalProgram irLossPrim ins1 [])
  check (dirL1 == 146.0 && irL1 == dirL1 && eqTensors irG1 dirG1 &&
         close irL2 dirL2 && closeTensors irG2 dirG2 &&
         closeTensors irVP dirVP && closeTensors irVG dirVG &&
         closeTensors irJP dirJP && closeTensors irJT dirJT &&
         eqTensors irPrimOut [TA.scalarTensor 146.0] && null irPrimDeriv &&
         strContains dumpLossGrad "permute [1,0]" &&
         strContains dumpLossGrad "matmul " &&
         strContains dumpLossGrad "reduce_broadcast [1]" &&
         strContains dumpLossGrad "expand_axis ")

  --    (b) Multi-output tensor composition (rectangular matmul, broadcast, permute, overlapping slice, repeated output, unused input)
  let gComp = okTA $ do
        let b0 = TA.emptyBuilder TA.defaultGraphBudget
        (x, b1) <- TA.addInput [3, 4] b0
        (w, b2) <- TA.addInput [4, 2] b1
        (bias, b3) <- TA.addInput [2] b2
        (_, b4) <- TA.declareInput [2, 2] b3       -- unused input
        (mm, b5) <- TA.addMatMul x w b4            -- [3, 2]
        (lin, b6) <- TA.addAdd mm bias b5          -- [3, 2]
        (s1, b7) <- TA.addSlice [0, 0] [2, 2] lin b6
        (s2, b8) <- TA.addSlice [1, 0] [2, 2] lin b7
        (ov, b9) <- TA.addMul s1 s2 b8             -- [2, 2]
        (tr, b10) <- TA.addPermute [1, 0] ov b9    -- [2, 2]
        (negT, b11) <- TA.addNeg tr b10
        (rs, b12) <- TA.addReshape [4] negT b11
        (ax0, b13) <- TA.addSumAxis 0 lin b12      -- [2]
        TA.finishGraph [rs, ax0, ax0] b13          -- repeated output ax0!
      irCompJvp = okIR (IR.buildJVPProgram defB gComp)
      irCompVjp = okIR (IR.buildVJPProgram defB gComp)
      dumpCompVjp = IR.dumpProgram irCompVjp
      cXs = [ mkT [3, 4] [0.5, -1, 2, 0.25, -0.5, 1.5, -2, 0.75, 1, -0.25, 0.5, -1.5]
            , mkT [4, 2] [1, -0.5, 0.25, 2, -1, 0.75, 0.5, -1.25]
            , mkT [2] [0.5, -0.75]
            , mkT [2, 2] [9, 8, 7, 6] ]
      cVs1 = [ mkT [3, 4] [1, 0, -1, 0.5, 0.25, -0.5, 1, 0, -0.5, 0.25, 0, 1]
             , mkT [4, 2] [0.5, 1, -0.5, 0.25, 1, -0.25, 0, 0.5]
             , mkT [2] [-0.25, 0.5]
             , mkT [2, 2] [1, 1, 1, 1] ]
      cVs2 = [ mkT [3, 4] [0, 1, 0.5, -1, 1, 0, -0.5, 0.25, 0.25, -1, 1, 0]
             , mkT [4, 2] [-0.25, 0.5, 1, -0.5, 0, 1, -0.5, 0.25]
             , mkT [2] [1.0, -0.5]
             , mkT [2, 2] [-2, 3, -4, 5] ]
      cWs1 = [mkT [4] [1, -2, 0.5, 1.5], mkT [2] [0.75, -0.5], mkT [2] [-1.25, 2.0]]
      cWs2 = [mkT [4] [-0.5, 1, 2, -1], mkT [2] [1.5, 0.25], mkT [2] [0.5, -1.5]]
      (taJP1, taJT1) = okTA (TA.jvp gComp cXs cVs1)
      (irJP1, irJT1) = okIR (IR.evalJVPProgram irCompJvp cXs cVs1)
      (taJP2, taJT2) = okTA (TA.jvp gComp cXs cVs2)
      (irJP2, irJT2) = okIR (IR.evalJVPProgram irCompJvp cXs cVs2)
      (taVP1, taVG1) = okTA (TA.vjp gComp cXs cWs1)
      (irVP1, irVG1) = okIR (IR.evalVJPProgram irCompVjp cXs cWs1)
      (taVP2, taVG2) = okTA (TA.vjp gComp cXs cWs2)
      (irVP2, irVG2) = okIR (IR.evalVJPProgram irCompVjp cXs cWs2)
      -- Also zero-extent tensor IR comparison
      gZero = okTA $ do
        let b0 = TA.emptyBuilder TA.defaultGraphBudget
        (a, b1) <- TA.addInput [0, 3] b0
        (b, b2) <- TA.addInput [3, 2] b1
        (c, b3) <- TA.addMatMul a b b2
        TA.finishGraph [c] b3
      irZeroVjp = okIR (IR.buildVJPProgram defB gZero)
      (zOut, zGs) = okIR (IR.evalVJPProgram irZeroVjp [mkT [0, 3] [], mkT [3, 2] [1, 2, 3, 4, 5, 6]] [mkT [0, 2] []])
  check (closeTensors taJP1 irJP1 && closeTensors taJT1 irJT1 &&
         closeTensors taJP2 irJP2 && closeTensors taJT2 irJT2 &&
         closeTensors taVP1 irVP1 && closeTensors taVG1 irVG1 &&
         closeTensors taVP2 irVP2 && closeTensors taVG2 irVG2 &&
         strContains dumpCompVjp "slice_add start=" &&
         strContains dumpCompVjp "zeros\n" &&
         T.shape (head zOut) == [0, 2] &&
         T.shape (head zGs) == [0, 3] &&
         eqTensor (last zGs) (mkT [3, 2] [0, 0, 0, 0, 0, 0]))

  -- 5. Linear DAG growth for chains of shared subexpressions (scalar + matrix)
  let c20 = buildSquareChainNodes 20
      c40 = buildSquareChainNodes 40
      c80 = buildSquareChainNodes 80
      g20 = okIR (IR.buildScalarGradProgram defB 1 c20 20)
      g40 = okIR (IR.buildScalarGradProgram defB 1 c40 40)
      g80 = okIR (IR.buildScalarGradProgram defB 1 c80 80)
      j20 = okIR (IR.buildScalarJVPProgram defB 1 c20 [20])
      j40 = okIR (IR.buildScalarJVPProgram defB 1 c40 [40])
      j80 = okIR (IR.buildScalarJVPProgram defB 1 c80 [80])
      (ch40Val, [ch40Grad]) = okIR (IR.evalGradProgram g40 [TA.scalarTensor 1.0])
      -- Matrix shared squaring chain
      m5 = okIR (IR.buildVJPProgram defB (buildMatMulChain 5))
      m10 = okIR (IR.buildVJPProgram defB (buildMatMulChain 10))
      m20 = okIR (IR.buildVJPProgram defB (buildMatMulChain 20))
  check (IR.programPrimalNodeCount g20 == 21 &&
         IR.programPrimalNodeCount g40 == 41 &&
         IR.programPrimalNodeCount g80 == 81 &&
         IR.programNodeCount g80 - IR.programNodeCount g40 ==
           2 * (IR.programNodeCount g40 - IR.programNodeCount g20) &&
         IR.programNodeCount j80 - IR.programNodeCount j40 ==
           2 * (IR.programNodeCount j40 - IR.programNodeCount j20) &&
         IR.programNodeCount m20 - IR.programNodeCount m10 ==
           2 * (IR.programNodeCount m10 - IR.programNodeCount m5) &&
         ch40Val == 1.0 && head (T.values ch40Grad) == 1099511627776.0)

  -- 6. Negative tests: invalid refs, invalid IR ops/shapes, wrong seeds, kind mismatch, domain failures
  let badInRef = IR.compileIRProgram defB IR.ProgPrimal [[]] [] [IR.IRPrimalIn 1] [0] []
      badSeedRef = IR.compileIRProgram defB IR.ProgJVP [[]] [[]] [IR.IRSeedIn 1] [0] [0]
      badSelfRef = IR.compileIRProgram defB IR.ProgPrimal [[]] [] [IR.IRAdd 0 0] [0] []
      badFwdRef = IR.compileIRProgram defB IR.ProgPrimal [[]] [] [IR.IRPrimalIn 0, IR.IRAdd 0 2] [1] []
      badOutRef = IR.compileIRProgram defB IR.ProgPrimal [[]] [] [IR.IRPrimalIn 0] [1] []
      badDerivOutRef = IR.compileIRProgram defB IR.ProgJVP [[]] [[]] [IR.IRPrimalIn 0] [0] [1]
      badBcastTgt = IR.compileIRProgram defB IR.ProgPrimal [[2, 3]] [] [IR.IRPrimalIn 0, IR.IRBroadcastTo [2, 4] 0] [1] []
      badRedTgt = IR.compileIRProgram defB IR.ProgPrimal [[2, 3]] [] [IR.IRPrimalIn 0, IR.IRReduceBroadcast [2, 4] 0] [1] []
      badSliceAdd = IR.compileIRProgram defB IR.ProgPrimal [[2, 3], [2, 2]] [] [IR.IRPrimalIn 0, IR.IRPrimalIn 1, IR.IRSliceAdd [0, 2] 0 1] [2] []
      badExpand = IR.compileIRProgram defB IR.ProgPrimal [[2, 3]] [] [IR.IRPrimalIn 0, IR.IRExpandAxis 3 2 0] [1] []
      badConstNaN = IR.compileIRProgram defB IR.ProgPrimal [] [] [IR.IRConst (TA.scalarTensor (0.0 / 0.0))] [0] []
      -- Runtime seed/input/kind checks
      wrongKind1 = IR.evalVJPProgram irCompJvp cXs cWs1
      wrongKind2 = IR.evalJVPProgram irCompVjp cXs cVs1
      wrongKind3 = IR.evalGradProgram irCompVjp cXs
      wrongInCnt = IR.evalGradProgram pPoly [TA.scalarTensor 1]
      wrongSeedCnt = IR.evalVJPProgram pVecVjp xy23 [TA.scalarTensor 1]
      wrongSeedRank = IR.evalJVPProgram pVecJvp xy23 [mkT [1] [1], TA.scalarTensor 1]
      wrongSeedShape = IR.evalJVPProgram irLossJvp ins1
                         [mkT [4] [1, 2, 3, 4], mkT [2, 1] [1, 1], mkT [1] [1], mkT [2, 1] [1, 1]]
      nanInput = IR.evalGradProgram pPoly [TA.scalarTensor (0.0 / 0.0), TA.scalarTensor 1]
      infSeed = IR.evalJVPProgram pVecJvp xy23 [TA.scalarTensor (1.0 / 0.0), TA.scalarTensor 1]
  check (isIRErr (IR.IRInvalidInputRef 0 1 1) badInRef &&
         isIRErr (IR.IRInvalidSeedRef 0 1 1) badSeedRef &&
         isIRErr (IR.IRInvalidNodeRef 0 0 0) badSelfRef &&
         isIRErr (IR.IRInvalidNodeRef 1 2 1) badFwdRef &&
         isIRErr (IR.IRInvalidOutputRef "primal" 0 1 1) badOutRef &&
         isIRErr (IR.IRInvalidOutputRef "deriv" 0 1 1) badDerivOutRef &&
         isIRErr (IR.IRInvalidBroadcastTarget 1 [2, 3] [2, 4]) badBcastTgt &&
         isIRErr (IR.IRInvalidReduceTarget 1 [2, 3] [2, 4]) badRedTgt &&
         isIRErr (IR.IRInvalidSliceAdd 2 [2, 3] [2, 2] [0, 2]) badSliceAdd &&
         isIRErr (IR.IRInvalidExpand 1 [2, 3] 3 2) badExpand &&
         isIRErr (IR.IRNonFiniteConstant 0 0) badConstNaN &&
         isIRErr (IR.IRProgramKindMismatch IR.ProgVJP IR.ProgJVP) wrongKind1 &&
         isIRErr (IR.IRProgramKindMismatch IR.ProgJVP IR.ProgVJP) wrongKind2 &&
         isIRErr (IR.IRProgramKindMismatch IR.ProgGrad IR.ProgVJP) wrongKind3 &&
         isIRErr (IR.IRWrongInputCount 2 1) wrongInCnt &&
         isIRErr (IR.IRWrongSeedCount 2 1) wrongSeedCnt &&
         isIRErr (IR.IRSeedShapeMismatch 0 [] [1]) wrongSeedRank &&
         isIRErr (IR.IRSeedShapeMismatch 0 [2, 2] [4]) wrongSeedShape &&
         isIRErr (IR.IRNonFiniteInput "primal" 0 0) nanInput &&
         isIRErr (IR.IRNonFiniteInput "seed" 0 0) infSeed)

  -- 7. Domain failures in reference interpreter (matching Numeric.Reverse / AutoDiff)
  let pLog = okIR (IR.compileScalarGrad defB 1 (\xs -> log (head xs)))
      pSqrt = okIR (IR.compileScalarGrad defB 1 (\xs -> sqrt (head xs)))
      pAbs = okIR (IR.compileScalarGrad defB 1 (\xs -> abs (head xs)))
      pSign = okIR (IR.compileScalarGrad defB 1 (\xs -> signum (head xs)))
      pAtanh = okIR (IR.compileScalarGrad defB 1 (\xs -> atanh (head xs)))
      domDiv0 = IR.evalGradProgram pRat [TA.scalarTensor 1, TA.scalarTensor 0]
      domLog0 = IR.evalGradProgram pLog [TA.scalarTensor 0]
      domLogNeg = IR.evalGradProgram pLog [TA.scalarTensor (-2)]
      domSqrtNeg = IR.evalGradProgram pSqrt [TA.scalarTensor (-1)]
      domSqrt0 = IR.evalGradProgram pSqrt [TA.scalarTensor 0]
      domAbs0 = IR.evalGradProgram pAbs [TA.scalarTensor 0]
      domSign0 = IR.evalGradProgram pSign [TA.scalarTensor 0]
      domAsin1 = IR.evalGradProgram pAsin [TA.scalarTensor 1]
      domAsin2 = IR.evalGradProgram pAsin [TA.scalarTensor 2]
      domAcosN1 = IR.evalGradProgram pAcos [TA.scalarTensor (-1)]
      domAcosh1 = IR.evalGradProgram pAcosh [TA.scalarTensor 1]
      domAcoshHalf = IR.evalGradProgram pAcosh [TA.scalarTensor 0.5]
      domAtanh1 = IR.evalGradProgram pAtanh [TA.scalarTensor 1]
      domOverflow = IR.evalGradProgram pPoly [TA.scalarTensor 1.0e200, TA.scalarTensor 1.0]
  check (isLeft domDiv0 && isLeft domLog0 && isLeft domLogNeg &&
         isLeft domSqrtNeg && isLeft domSqrt0 && isLeft domAbs0 &&
         isLeft domSign0 && isLeft domAsin1 && isLeft domAsin2 &&
         isLeft domAcosN1 && isLeft domAcosh1 && isLeft domAcoshHalf &&
         isLeft domAtanh1 && isLeft domOverflow)

  -- 8. Exact separate node-budget boundaries (primal construction vs derivative expansion) & storage budget
  let polyNodes = [R.Input 0, R.Input 1, R.Mul 0 0, R.Mul 2 1, R.Add 3 0]
      pExactP = IR.programPrimalNodeCount pPoly
      pExactD = IR.programDerivNodeCount pPoly
      -- Separate primal budget boundary on scalar DAG
      okPrimalLim = IR.buildScalarGradProgram (defB { IR.derivMaxPrimalNodes = pExactP }) 2 polyNodes 4
      failPrimalLim = IR.buildScalarGradProgram (defB { IR.derivMaxPrimalNodes = pExactP - 1 }) 2 polyNodes 4
      -- Separate derivative expansion budget boundary on scalar DAG
      okDerivLim = IR.buildScalarGradProgram (defB { IR.derivMaxDerivNodes = pExactD }) 2 polyNodes 4
      failDerivLim = IR.buildScalarGradProgram (defB { IR.derivMaxDerivNodes = pExactD - 1 }) 2 polyNodes 4
      -- Separate derivative expansion budget boundary on tensor VJP
      tExactD = IR.programDerivNodeCount irCompVjp
      okTensorD = IR.buildVJPProgram (defB { IR.derivMaxDerivNodes = tExactD }) gComp
      failTensorD = IR.buildVJPProgram (defB { IR.derivMaxDerivNodes = tExactD - 1 }) gComp
      -- Trace construction budget failure (returns Left, no partial program)
      failTraceB = IR.compileScalarGrad (defB { IR.derivMaxPrimalNodes = 6 }) 2 polyFn
      okTraceB = IR.compileScalarGrad (defB { IR.derivMaxPrimalNodes = 7 }) 2 polyFn
      -- Storage budget failure
      failStorageB = IR.buildVJPProgram (defB { IR.derivMaxTotalBytes = 64 }) gLoss
  check (not (isLeft okPrimalLim) &&
         isIRErr (IR.IRPrimalBudgetExceeded (pExactP - 1) pExactP) failPrimalLim &&
         not (isLeft okDerivLim) &&
         isIRErr (IR.IRDerivBudgetExceeded (pExactD - 1) pExactD) failDerivLim &&
         not (isLeft okTensorD) &&
         isIRErr (IR.IRDerivBudgetExceeded (tExactD - 1) tExactD) failTensorD &&
         isLeft failTraceB && not (isLeft okTraceB) &&
         isLeft failStorageB)
