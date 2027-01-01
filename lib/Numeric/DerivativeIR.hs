-- Inspectable, shape-checked, topologically ordered symbolic derivative
-- DAG/IR with deterministic text serialization (`fasths-deriv-ir v1`) and
-- a simple reference interpreter. Separates program construction and
-- derivative expansion from value/seed binding and execution.
module Numeric.DerivativeIR
  ( ProgramKind(..)
  , IROp(..)
  , IRNode(..)
  , DerivProgram
  , DerivBudget(..)
  , defaultDerivBudget
  , IRError(..)
  , buildPrimalProgram
  , buildJVPProgram
  , buildVJPProgram
  , buildGradProgram
  , buildScalarPrimalProgram
  , buildScalarJVPProgram
  , buildScalarVJPProgram
  , buildScalarGradProgram
  , compileScalarGrad
  , compileScalarJVP
  , compileScalarVJP
  , compileIRProgram
  , programKind
  , programPrimalInputShapes
  , programSeedInputShapes
  , programNodes
  , programNodeCount
  , programPrimalNodeCount
  , programDerivNodeCount
  , programPrimalOutputs
  , programDerivOutputs
  , programPrimalOutputShapes
  , programDerivOutputShapes
  , dumpProgram
  , evalProgram
  , evalJVPProgram
  , evalVJPProgram
  , evalGradProgram
  , formatIRError
  ) where

import FastPrelude
import qualified Data.Matrix as M
import qualified Data.Str.Builder as B
import qualified Data.Tensor as T
import qualified Data.Vector as V
import qualified Numeric.Reverse as R
import Numeric.Stable (finite, hypot)
import qualified Numeric.TensorAD as TA

-- =========================================================================
-- Public Types
-- =========================================================================

data ProgramKind
  = ProgPrimal
  | ProgJVP
  | ProgVJP
  | ProgGrad
  deriving (Eq, Show)

data IROp
  = IRPrimalIn Int
  | IRSeedIn Int
  | IRConst (T.Tensor Double)
  | IRZeros [Int]
  | IRFill [Int] Double
  | IRAdd Int Int
  | IRSub Int Int
  | IRMul Int Int
  | IRDiv Int Int
  | IRNeg Int
  | IRAbs Int
  | IRSign Int
  | IRExp Int
  | IRLog Int
  | IRSin Int
  | IRCos Int
  | IRSqrt Int
  | IRTanh Int
  | IRTan Int
  | IRAsin Int
  | IRAcos Int
  | IRAtan Int
  | IRSinh Int
  | IRCosh Int
  | IRAsinh Int
  | IRAcosh Int
  | IRAtanh Int
  | IRSignNonZero Int
  | IRZeroNonZero Int
  | IRSech2 Int
  | IRInvOnePlusSq Int
  | IRInvHypot1 Int
  | IRReshape [Int] Int
  | IRPermute [Int] Int
  | IRSlice [Int] [Int] Int
  | IRSliceAdd [Int] Int Int
  | IRSumAxis Int Int
  | IRExpandAxis Int Int Int
  | IRBroadcastTo [Int] Int
  | IRReduceBroadcast [Int] Int
  | IRMatMul Int Int

sameTensorBits :: T.Tensor Double -> T.Tensor Double -> Bool
sameTensorBits a b =
  if T.shape a /= T.shape b then False
  else let va = V.fromList (T.values a)
           vb = V.fromList (T.values b)
           n = V.length va
           go i = if i == n then True
                  else if f64ToBits (va V.! i) == f64ToBits (vb V.! i) then go (i + 1)
                  else False
       in V.length vb == n && go 0

instance Eq IROp where
  IRPrimalIn a == IRPrimalIn b = a == b
  IRSeedIn a == IRSeedIn b = a == b
  IRConst a == IRConst b = sameTensorBits a b
  IRZeros a == IRZeros b = a == b
  IRFill s1 x1 == IRFill s2 x2 = s1 == s2 && f64ToBits x1 == f64ToBits x2
  IRAdd a b == IRAdd c d = a == c && b == d
  IRSub a b == IRSub c d = a == c && b == d
  IRMul a b == IRMul c d = a == c && b == d
  IRDiv a b == IRDiv c d = a == c && b == d
  IRNeg a == IRNeg b = a == b
  IRAbs a == IRAbs b = a == b
  IRSign a == IRSign b = a == b
  IRExp a == IRExp b = a == b
  IRLog a == IRLog b = a == b
  IRSin a == IRSin b = a == b
  IRCos a == IRCos b = a == b
  IRSqrt a == IRSqrt b = a == b
  IRTanh a == IRTanh b = a == b
  IRTan a == IRTan b = a == b
  IRAsin a == IRAsin b = a == b
  IRAcos a == IRAcos b = a == b
  IRAtan a == IRAtan b = a == b
  IRSinh a == IRSinh b = a == b
  IRCosh a == IRCosh b = a == b
  IRAsinh a == IRAsinh b = a == b
  IRAcosh a == IRAcosh b = a == b
  IRAtanh a == IRAtanh b = a == b
  IRSignNonZero a == IRSignNonZero b = a == b
  IRZeroNonZero a == IRZeroNonZero b = a == b
  IRSech2 a == IRSech2 b = a == b
  IRInvOnePlusSq a == IRInvOnePlusSq b = a == b
  IRInvHypot1 a == IRInvHypot1 b = a == b
  IRReshape s1 a == IRReshape s2 b = s1 == s2 && a == b
  IRPermute p1 a == IRPermute p2 b = p1 == p2 && a == b
  IRSlice s1 d1 a == IRSlice s2 d2 b = s1 == s2 && d1 == d2 && a == b
  IRSliceAdd s1 b1 p1 == IRSliceAdd s2 b2 p2 = s1 == s2 && b1 == b2 && p1 == p2
  IRSumAxis x1 a == IRSumAxis x2 b = x1 == x2 && a == b
  IRExpandAxis x1 e1 a == IRExpandAxis x2 e2 b = x1 == x2 && e1 == e2 && a == b
  IRBroadcastTo s1 a == IRBroadcastTo s2 b = s1 == s2 && a == b
  IRReduceBroadcast s1 a == IRReduceBroadcast s2 b = s1 == s2 && a == b
  IRMatMul a b == IRMatMul c d = a == c && b == d
  _ == _ = False

data IRNode = IRNode
  { irNodeId    :: Int
  , irNodeShape :: [Int]
  , irNodeElems :: Int
  , irNodeBytes :: Int
  , irNodeOp    :: IROp
  } deriving (Eq)

data DerivBudget = DerivBudget
  { derivMaxPrimalNodes :: Int
  , derivMaxDerivNodes  :: Int
  , derivMaxTensorBytes :: Int
  , derivMaxTotalBytes  :: Int
  , derivMaxRank        :: Int
  } deriving (Eq, Show)

defaultDerivBudget :: DerivBudget
defaultDerivBudget = DerivBudget
  { derivMaxPrimalNodes = 65536
  , derivMaxDerivNodes  = 262144
  , derivMaxTensorBytes = 67108864
  , derivMaxTotalBytes  = 536870912
  , derivMaxRank        = 32
  }

data IRError
  = IRInvalidBudget Str
  | IRPrimalBudgetExceeded Int Int
  | IRDerivBudgetExceeded Int Int
  | IRStorageBudgetExceeded Int Int Int
  | IRRankExceeded Int Int Int
  | IRInvalidShape Int [Int]
  | IRSizeOverflow Int [Int]
  | IRInvalidInputRef Int Int Int
  | IRInvalidSeedRef Int Int Int
  | IRInvalidNodeRef Int Int Int
  | IRInvalidOutputRef Str Int Int Int
  | IRUnsupportedOp Int Str
  | IRIncompatibleBroadcast Int [Int] [Int]
  | IRInvalidBroadcastTarget Int [Int] [Int]
  | IRInvalidReduceTarget Int [Int] [Int]
  | IRInvalidReshape Int [Int] [Int]
  | IRInvalidPermutation Int [Int] Int
  | IRInvalidSlice Int [Int] [Int] [Int]
  | IRInvalidSliceAdd Int [Int] [Int] [Int]
  | IRInvalidAxis Int Int Int
  | IRInvalidExpand Int [Int] Int Int
  | IRInvalidMatMulRank Int [Int] [Int]
  | IRInvalidMatMulInner Int [Int] [Int]
  | IRNonScalarOutput Int [Int]
  | IRProgramKindMismatch ProgramKind ProgramKind
  | IRWrongInputCount Int Int
  | IRWrongSeedCount Int Int
  | IRInputShapeMismatch Int [Int] [Int]
  | IRSeedShapeMismatch Int [Int] [Int]
  | IRNonFiniteConstant Int Int
  | IRNonFiniteInput Str Int Int
  | IRDomainError Int Str Int
  | IRNonFiniteValue Int Int
  | IRTraceFailed Str
  deriving (Eq, Show)

-- Opaque immutable validated derivative program.
data DerivProgram = DerivProgram
  { dpKind         :: ProgramKind
  , dpPrimalInputs :: V.Vector [Int]
  , dpSeedInputs   :: V.Vector [Int]
  , dpNodes        :: V.Vector IRNode
  , dpPrimalCount  :: Int
  , dpPrimalOuts   :: V.Vector Int
  , dpDerivOuts    :: V.Vector Int
  }

-- =========================================================================
-- Low-Level Checked Shape, Budget, and Non-Recursive Math Utilities
-- =========================================================================

maxF64Elements :: Int
maxF64Elements = quot maxBound 8

validateDerivBudget :: DerivBudget -> Either IRError ()
validateDerivBudget b =
  if derivMaxPrimalNodes b < 0 then Left (IRInvalidBudget "derivMaxPrimalNodes must be nonnegative")
  else if derivMaxDerivNodes b < 0 then Left (IRInvalidBudget "derivMaxDerivNodes must be nonnegative")
  else if derivMaxTensorBytes b < 0 then Left (IRInvalidBudget "derivMaxTensorBytes must be nonnegative")
  else if derivMaxTotalBytes b < 0 then Left (IRInvalidBudget "derivMaxTotalBytes must be nonnegative")
  else if derivMaxRank b < 0 then Left (IRInvalidBudget "derivMaxRank must be nonnegative")
  else Right ()

checkedShapeBytes :: Int -> Int -> Int -> [Int] -> Either IRError (Int, Int)
checkedShapeBytes ctxIdx rankLim byteLim ds =
  let r = length ds
      go n xs =
        case xs of
          [] ->
            if n > maxF64Elements then Left (IRSizeOverflow ctxIdx ds)
            else let bytes = n * 8
                 in if bytes > byteLim then Left (IRStorageBudgetExceeded ctxIdx byteLim bytes)
                    else Right (n, bytes)
          (d:rest) ->
            if d < 0 then Left (IRInvalidShape ctxIdx ds)
            else if d > 0 && n > quot maxBound d then Left (IRSizeOverflow ctxIdx ds)
            else go (n * d) rest
  in if r > rankLim then Left (IRRankExceeded ctxIdx rankLim r)
     else go 1 ds

addCheckedBytes :: Int -> Int -> Int -> Int -> Either IRError Int
addCheckedBytes ctxIdx lim acc b =
  if acc > maxBound - b then Left (IRSizeOverflow ctxIdx [acc, b])
  else let next = acc + b
       in if next > lim then Left (IRStorageBudgetExceeded ctxIdx lim next)
          else Right next

tensorVec :: T.Tensor Double -> V.Vector Double
tensorVec t = V.fromList (T.values t)

wrapTensor :: [Int] -> V.Vector Double -> T.Tensor Double
wrapTensor ds v =
  case T.fromList ds (V.toList v) of
    Just t -> t
    Nothing -> panic "Numeric.DerivativeIR: internal shape mismatch"

packIntList :: [Int] -> [Int]
packIntList xs = V.toList (V.fromList xs)

zerosBuf :: Int -> [Double]
zerosBuf n =
  let go i buf = if i == n then buf else go (i + 1) (primListPoke buf i 0.0)
  in if n == 0 then [] else go 0 (primListAlloc n)

zerosVec :: Int -> V.Vector Double
zerosVec n = V.fromList (zerosBuf n)

fillVec :: Int -> Double -> V.Vector Double
fillVec n x =
  let go i buf = if i == n then V.fromList buf else go (i + 1) (primListPoke buf i x)
  in if n == 0 then V.fromList [] else go 0 (primListAlloc n)

copyVecToBuf :: V.Vector Double -> [Double]
copyVecToBuf v =
  let n = V.length v
      go i buf = if i == n then buf else go (i + 1) (primListPoke buf i (v V.! i))
  in if n == 0 then [] else go 0 (primListAlloc n)

firstNonFinite :: V.Vector Double -> Int
firstNonFinite v =
  let n = V.length v
      go i = if i == n then -1
             else if finite (v V.! i) then go (i + 1)
             else i
  in go 0

shapeElemsFast :: [Int] -> Int
shapeElemsFast ds = foldl (*) 1 ds

rowStrides :: [Int] -> [Int]
rowStrides ds =
  let go xs st acc =
        case xs of
          [] -> acc
          (d:rest) -> go rest (st * d) (st : acc)
  in go (reverse ds) 1 []

mappedBroadcastStrides :: [Int] -> [Int] -> [Int]
mappedBroadcastStrides dst src =
  let rDst = length dst
      rSrc = length src
      stSrc = rowStrides src
      pad = replicate (rDst - rSrc) 0
      mapped = zipWith (\d s -> if d == 1 then 0 else s) src stSrc
  in pad ++ mapped

-- Non-recursive IEEE-754 atan/asin/acos matching FastPrelude bit-for-bit,
-- allowing static native stack verification without --recursion-limit.
atanSmallIR :: Double -> Double
atanSmallIR u =
  let u2 = u * u
  in u * (1.0 + u2 * (-3.33333333333333333333e-1
       + u2 * (0.2
       + u2 * (-1.42857142857142857143e-1
       + u2 * (1.11111111111111111111e-1
       + u2 * (-9.09090909090909090909e-2
       + u2 * (7.69230769230769230769e-2
       + u2 * (-6.66666666666666666667e-2
       + u2 * (5.88235294117647058824e-2
       + u2 * (-5.26315789473684210526e-2
       + u2 * (4.76190476190476190476e-2
       + u2 * (-4.34782608695652173913e-2))))))))))))

atanUnitIR :: Double -> Double
atanUnitIR x =
  if x > 0.2679491924311227 then
    let t = (x * 1.73205080756887729353 - 1.0) / (1.73205080756887729353 + x)
    in 0.52359877559829887308 + atanSmallIR t
  else atanSmallIR x

atanPosIR :: Double -> Double
atanPosIR x =
  if x > 1.0 then 1.57079632679489661923 - atanUnitIR (1.0 / x)
  else atanUnitIR x

atanNonRec :: Double -> Double
atanNonRec x =
  if x /= x then x
  else if x < 0.0 then negate (atanPosIR (negate x))
  else atanPosIR x

asinNonRec :: Double -> Double
asinNonRec x =
  if x /= x || x < -1.0 || x > 1.0 then 0.0 / 0.0
  else if x == 1.0 then 1.57079632679489661923
  else if x == -1.0 then -1.57079632679489661923
  else atanNonRec (x / sqrt (1.0 - x * x))

acosNonRec :: Double -> Double
acosNonRec x =
  if x /= x || x < -1.0 || x > 1.0 then 0.0 / 0.0
  else if x == -1.0 then 3.14159265358979323846
  else 2.0 * atanNonRec (sqrt ((1.0 - x) / (1.0 + x)))

-- =========================================================================
-- Shape Validation for IR Ops
-- =========================================================================

broadcastShape :: Int -> [Int] -> [Int] -> Either IRError [Int]
broadcastShape idx a b =
  let na = length a
      nb = length b
      n = if na > nb then na else nb
      ea = replicate (n - na) 1 ++ a
      eb = replicate (n - nb) 1 ++ b
      go xs ys acc =
        case xs of
          [] -> case ys of
            [] -> Right (reverse acc)
            _ -> Left (IRIncompatibleBroadcast idx a b)
          (x:xs1) -> case ys of
            [] -> Left (IRIncompatibleBroadcast idx a b)
            (y:ys1) ->
              if x == 1 then go xs1 ys1 (y : acc)
              else if y == 1 || x == y then go xs1 ys1 (x : acc)
              else Left (IRIncompatibleBroadcast idx a b)
  in go ea eb []

canBroadcastTo :: [Int] -> [Int] -> Bool
canBroadcastTo src dst =
  let rs = length src
      rd = length dst
      go xs ys =
        case xs of
          [] -> case ys of
            [] -> True
            _ -> False
          (x:xs1) -> case ys of
            [] -> False
            (y:ys1) -> if x == 1 || x == y then go xs1 ys1 else False
  in rs <= rd && go src (drop (rd - rs) dst)

validatePermutation :: Int -> [Int] -> [Int] -> Either IRError [Int]
validatePermutation idx sh perm =
  let r = length sh
      shP = packIntList sh
      initSeen i buf = if i == r then buf else initSeen (i + 1) (primListPoke buf i 0)
      check ps seen acc =
        case ps of
          [] -> Right (reverse acc)
          (p:rest) ->
            if p < 0 || p >= r then Left (IRInvalidPermutation idx perm r)
            else if primPackedAt seen p /= 0 then Left (IRInvalidPermutation idx perm r)
            else check rest (primListPoke seen p 1) (primPackedAt shP p : acc)
  in if length perm /= r then Left (IRInvalidPermutation idx perm r)
     else if r == 0 then Right []
     else check perm (initSeen 0 (primListAlloc r)) []

invPerm :: [Int] -> [Int]
invPerm perm =
  let r = length perm
      go k ps buf =
        case ps of
          [] -> buf
          (p:rest) -> go (k + 1) rest (primListPoke buf p k)
  in if r == 0 then [] else go 0 perm (primListAlloc r)

validateSlice :: Int -> [Int] -> [Int] -> [Int] -> Either IRError [Int]
validateSlice idx sh start dims =
  let r = length sh
      ok ss ds ns =
        case ss of
          [] -> case ds of
            [] -> case ns of
              [] -> True
              _ -> False
            _ -> False
          (s:ss1) -> case ds of
            [] -> False
            (d:ds1) -> case ns of
              [] -> False
              (n:ns1) -> if s >= 0 && d >= 0 && d <= n && s <= n - d then ok ss1 ds1 ns1 else False
  in if length start /= r || length dims /= r || not (ok start dims sh)
     then Left (IRInvalidSlice idx sh start dims)
     else Right dims

validateSliceAdd :: Int -> [Int] -> [Int] -> [Int] -> Either IRError [Int]
validateSliceAdd idx baseSh patchSh start =
  let r = length baseSh
      ok ss ps bs =
        case ss of
          [] -> case ps of
            [] -> case bs of
              [] -> True
              _ -> False
            _ -> False
          (s:ss1) -> case ps of
            [] -> False
            (p:ps1) -> case bs of
              [] -> False
              (b:bs1) -> if s >= 0 && p >= 0 && p <= b && s <= b - p then ok ss1 ps1 bs1 else False
  in if length start /= r || length patchSh /= r || not (ok start patchSh baseSh)
     then Left (IRInvalidSliceAdd idx baseSh patchSh start)
     else Right baseSh

validateSumAxis :: Int -> [Int] -> Int -> Either IRError [Int]
validateSumAxis idx sh axis =
  let r = length sh
  in if axis < 0 || axis >= r then Left (IRInvalidAxis idx axis r)
     else Right (take axis sh ++ drop (axis + 1) sh)

validateExpandAxis :: Int -> [Int] -> Int -> Int -> Either IRError [Int]
validateExpandAxis idx sh axis ext =
  let r = length sh
  in if axis < 0 || axis > r || ext < 0 then Left (IRInvalidExpand idx sh axis ext)
     else Right (take axis sh ++ (ext : drop axis sh))

validateMatMul :: Int -> [Int] -> [Int] -> Either IRError [Int]
validateMatMul idx shA shB =
  case (shA, shB) of
    ([m, k1], [k2, n]) ->
      if k1 /= k2 then Left (IRInvalidMatMulInner idx shA shB)
      else Right [m, n]
    _ -> Left (IRInvalidMatMulRank idx shA shB)

-- =========================================================================
-- Internal IR Builder State (Checked Emission with Separate Budgets)
-- =========================================================================

data EmitState = EmitState
  { esBudget       :: DerivBudget
  , esPrimalInputs :: V.Vector [Int]
  , esSeedInputs   :: V.Vector [Int]
  , esNodesRev     :: [IRNode]
  , esNodeCount    :: Int
  , esPrimalCount  :: Int
  , esDerivCount   :: Int
  , esTotalBytes   :: Int
  , esPhaseDeriv   :: Bool
  }

initEmitState :: DerivBudget -> [[Int]] -> [[Int]] -> Either IRError EmitState
initEmitState budget pIns sIns =
  case validateDerivBudget budget of
    Left err -> Left err
    Right () ->
      let checkList baseIdx xs acc totBytes =
            case xs of
              [] -> Right (V.fromList (reverse acc), totBytes)
              (sh:rest) ->
                case checkedShapeBytes baseIdx (derivMaxRank budget) (derivMaxTensorBytes budget) sh of
                  Left err -> Left err
                  Right (_, by) ->
                    case addCheckedBytes baseIdx (derivMaxTotalBytes budget) totBytes by of
                      Left err -> Left err
                      Right nextB -> checkList (baseIdx - 1) rest (sh : acc) nextB
      in case checkList (-1) pIns [] 0 of
           Left err -> Left err
           Right (pV, _) ->
             case checkList (-1 - V.length pV) sIns [] 0 of
               Left err -> Left err
               Right (sV, _) ->
                 Right (EmitState budget pV sV [] 0 0 0 0 False)

lookupNode :: Int -> EmitState -> Either IRError IRNode
lookupNode ref st =
  let n = esNodeCount st
  in if ref < 0 || ref >= n then Left (IRInvalidNodeRef n ref n)
     else Right (esNodesRev st !! (n - 1 - ref))

emitOp :: IROp -> EmitState -> Either IRError (Int, EmitState)
emitOp op st =
  let b = esBudget st
      idx = esNodeCount st
      inDeriv = esPhaseDeriv st
      budgetCheck =
        if inDeriv then
          if esDerivCount st + 1 > derivMaxDerivNodes b
          then Left (IRDerivBudgetExceeded (derivMaxDerivNodes b) (esDerivCount st + 1))
          else Right ()
        else
          if esPrimalCount st + 1 > derivMaxPrimalNodes b
          then Left (IRPrimalBudgetExceeded (derivMaxPrimalNodes b) (esPrimalCount st + 1))
          else Right ()
      refN r = lookupNode r st
      unaryRef r =
        case refN r of
          Left e -> Left e
          Right nr -> Right (irNodeShape nr)
      binaryBroadcast a bRef =
        case refN a of
          Left e -> Left e
          Right na -> case refN bRef of
            Left e -> Left e
            Right nb -> broadcastShape idx (irNodeShape na) (irNodeShape nb)
      inferShape = case op of
        IRPrimalIn k ->
          let n = V.length (esPrimalInputs st)
          in if k < 0 || k >= n then Left (IRInvalidInputRef idx k n)
             else Right (esPrimalInputs st V.! k)
        IRSeedIn k ->
          let n = V.length (esSeedInputs st)
          in if k < 0 || k >= n then Left (IRInvalidSeedRef idx k n)
             else Right (esSeedInputs st V.! k)
        IRConst t ->
          let bad = firstNonFinite (tensorVec t)
          in if bad >= 0 then Left (IRNonFiniteConstant idx bad)
             else Right (T.shape t)
        IRZeros ds -> Right ds
        IRFill ds x ->
          if not (finite x) then Left (IRNonFiniteConstant idx 0)
          else Right ds
        IRAdd a bRef -> binaryBroadcast a bRef
        IRSub a bRef -> binaryBroadcast a bRef
        IRMul a bRef -> binaryBroadcast a bRef
        IRDiv a bRef -> binaryBroadcast a bRef
        IRNeg a -> unaryRef a
        IRAbs a -> unaryRef a
        IRSign a -> unaryRef a
        IRExp a -> unaryRef a
        IRLog a -> unaryRef a
        IRSin a -> unaryRef a
        IRCos a -> unaryRef a
        IRSqrt a -> unaryRef a
        IRTanh a -> unaryRef a
        IRTan a -> unaryRef a
        IRAsin a -> unaryRef a
        IRAcos a -> unaryRef a
        IRAtan a -> unaryRef a
        IRSinh a -> unaryRef a
        IRCosh a -> unaryRef a
        IRAsinh a -> unaryRef a
        IRAcosh a -> unaryRef a
        IRAtanh a -> unaryRef a
        IRSignNonZero a -> unaryRef a
        IRZeroNonZero a -> unaryRef a
        IRSech2 a -> unaryRef a
        IRInvOnePlusSq a -> unaryRef a
        IRInvHypot1 a -> unaryRef a
        IRReshape ds a ->
          case refN a of
            Left e -> Left e
            Right na ->
              case checkedShapeBytes idx (derivMaxRank b) (derivMaxTensorBytes b) ds of
                Left e -> Left e
                Right (elNew, _) ->
                  if elNew /= irNodeElems na then Left (IRInvalidReshape idx (irNodeShape na) ds)
                  else Right ds
        IRPermute perm a ->
          case refN a of
            Left e -> Left e
            Right na -> validatePermutation idx (irNodeShape na) perm
        IRSlice start dims a ->
          case refN a of
            Left e -> Left e
            Right na -> validateSlice idx (irNodeShape na) start dims
        IRSliceAdd start baseRef patchRef ->
          case refN baseRef of
            Left e -> Left e
            Right nb -> case refN patchRef of
              Left e -> Left e
              Right np -> validateSliceAdd idx (irNodeShape nb) (irNodeShape np) start
        IRSumAxis axis a ->
          case refN a of
            Left e -> Left e
            Right na -> validateSumAxis idx (irNodeShape na) axis
        IRExpandAxis axis ext a ->
          case refN a of
            Left e -> Left e
            Right na -> validateExpandAxis idx (irNodeShape na) axis ext
        IRBroadcastTo targetSh a ->
          case refN a of
            Left e -> Left e
            Right na ->
              if canBroadcastTo (irNodeShape na) targetSh then Right targetSh
              else Left (IRInvalidBroadcastTarget idx (irNodeShape na) targetSh)
        IRReduceBroadcast targetSh a ->
          case refN a of
            Left e -> Left e
            Right na ->
              if canBroadcastTo targetSh (irNodeShape na) then Right targetSh
              else Left (IRInvalidReduceTarget idx (irNodeShape na) targetSh)
        IRMatMul a bRef ->
          case refN a of
            Left e -> Left e
            Right na -> case refN bRef of
              Left e -> Left e
              Right nb -> validateMatMul idx (irNodeShape na) (irNodeShape nb)
  in case budgetCheck of
       Left err -> Left err
       Right () ->
         case inferShape of
           Left err -> Left err
           Right outSh ->
             case checkedShapeBytes idx (derivMaxRank b) (derivMaxTensorBytes b) outSh of
               Left err -> Left err
               Right (el, by) ->
                 case addCheckedBytes idx (derivMaxTotalBytes b) (esTotalBytes st) by of
                   Left err -> Left err
                   Right nextBytes ->
                     let node = IRNode idx outSh el by op
                         st1 = st { esNodesRev = node : esNodesRev st
                                  , esNodeCount = idx + 1
                                  , esPrimalCount = if inDeriv then esPrimalCount st else esPrimalCount st + 1
                                  , esDerivCount = if inDeriv then esDerivCount st + 1 else esDerivCount st
                                  , esTotalBytes = nextBytes }
                     in Right (idx, st1)

finalizeProgram :: ProgramKind -> [Int] -> [Int] -> EmitState -> Either IRError DerivProgram
finalizeProgram kind pOuts dOuts st =
  let n = esNodeCount st
      checkOuts label pos rs =
        case rs of
          [] -> Right ()
          (r:rest) ->
            if r < 0 || r >= n then Left (IRInvalidOutputRef label pos r n)
            else checkOuts label (pos + 1) rest
  in case checkOuts "primal" 0 pOuts of
       Left err -> Left err
       Right () ->
         case checkOuts "deriv" 0 dOuts of
           Left err -> Left err
           Right () ->
             Right (DerivProgram kind (esPrimalInputs st) (esSeedInputs st)
                      (V.fromList (reverse (esNodesRev st))) (esPrimalCount st)
                      (V.fromList pOuts) (V.fromList dOuts))

compileIRProgram :: DerivBudget -> ProgramKind -> [[Int]] -> [[Int]] -> [IROp] -> [Int] -> [Int]
                 -> Either IRError DerivProgram
compileIRProgram budget kind pIns sIns ops pOuts dOuts =
  case initEmitState budget pIns sIns of
    Left err -> Left err
    Right st0 ->
      let go xs st =
            case xs of
              [] -> finalizeProgram kind pOuts dOuts st
              (op:rest) ->
                case emitOp op st of
                  Left err -> Left err
                  Right (_, st1) -> go rest st1
      in go ops st0

-- =========================================================================
-- Lowering TensorAD Ops & Reverse.Node Ops to Primal IR
-- =========================================================================

tensorOpToIR :: TA.TensorOp -> IROp
tensorOpToIR op = case op of
  TA.OpInput k -> IRPrimalIn k
  TA.OpConst t -> IRConst t
  TA.OpAdd a b -> IRAdd a b
  TA.OpSub a b -> IRSub a b
  TA.OpMul a b -> IRMul a b
  TA.OpNeg a -> IRNeg a
  TA.OpReshape ds a -> IRReshape ds a
  TA.OpPermute p a -> IRPermute p a
  TA.OpSlice s d a -> IRSlice s d a
  TA.OpSumAxis ax a -> IRSumAxis ax a
  TA.OpMatMul a b -> IRMatMul a b

scalarNodeToIR :: R.Node -> IROp
scalarNodeToIR node = case node of
  R.Input k -> IRPrimalIn k
  R.Literal x -> IRConst (TA.scalarTensor x)
  R.Add a b -> IRAdd a b
  R.Sub a b -> IRSub a b
  R.Mul a b -> IRMul a b
  R.Div a b -> IRDiv a b
  R.Neg a -> IRNeg a
  R.Abs a -> IRAbs a
  R.Sign a -> IRSign a
  R.Exp a -> IRExp a
  R.Log a -> IRLog a
  R.Sin a -> IRSin a
  R.Cos a -> IRCos a
  R.Sqrt a -> IRSqrt a
  R.Tanh a -> IRTanh a
  R.Tan a -> IRTan a
  R.Asin a -> IRAsin a
  R.Acos a -> IRAcos a
  R.Atan a -> IRAtan a
  R.Sinh a -> IRSinh a
  R.Cosh a -> IRCosh a
  R.Asinh a -> IRAsinh a
  R.Acosh a -> IRAcosh a
  R.Atanh a -> IRAtanh a

emitPrimalOps :: [IROp] -> EmitState -> Either IRError EmitState
emitPrimalOps ops st0 =
  let go xs st =
        case xs of
          [] -> Right st
          (op:rest) ->
            case emitOp op st of
              Left err -> Left err
              Right (_, st1) -> go rest st1
  in go ops st0

-- =========================================================================
-- Core JVP and VJP/Grad Symbolic DAG Generators (Linear DAG Growth)
-- =========================================================================

initMaybeArr :: Int -> [Maybe Int]
initMaybeArr n =
  let go i buf = if i == n then buf else go (i + 1) (primListPoke buf i Nothing)
  in if n == 0 then [] else go 0 (primListAlloc n)

bcastIfNeeded :: [Int] -> [Int] -> Int -> EmitState -> Either IRError (Int, EmitState)
bcastIfNeeded srcSh dstSh ref st =
  if srcSh == dstSh then Right (ref, st)
  else emitOp (IRBroadcastTo dstSh ref) st

reduceIfNeeded :: [Int] -> [Int] -> Int -> EmitState -> Either IRError (Int, EmitState)
reduceIfNeeded srcSh dstSh ref st =
  if srcSh == dstSh then Right (ref, st)
  else emitOp (IRReduceBroadcast dstSh ref) st

accumAdjSlot :: [Maybe Int] -> Int -> Int -> EmitState -> Either IRError ([Maybe Int], EmitState)
accumAdjSlot slots idx contrib st =
  case primPackedAt slots idx of
    Nothing -> Right (primListPoke slots idx (Just contrib), st)
    Just cur ->
      case emitOp (IRAdd cur contrib) st of
        Left e -> Left e
        Right (sumRef, st1) -> Right (primListPoke slots idx (Just sumRef), st1)

emitChainScale :: Int -> Maybe Int -> EmitState -> Either IRError (Maybe Int, EmitState)
emitChainScale loc mDa st =
  case mDa of
    Nothing -> Right (Nothing, st)
    Just da ->
      case emitOp (IRMul loc da) st of
        Left e -> Left e
        Right (r, st1) -> Right (Just r, st1)

emitUnaryKernelJVP :: (Int -> IROp) -> Int -> Maybe Int -> EmitState -> Either IRError (Maybe Int, EmitState)
emitUnaryKernelJVP locOp a mDa st =
  case mDa of
    Nothing -> Right (Nothing, st)
    Just da -> do
      (dRef, st1) <- emitOp (locOp a) st
      (r, st2) <- emitOp (IRMul dRef da) st1
      Right (Just r, st2)

jvpAddSub :: Bool -> [Int] -> [Int] -> [Int] -> Maybe Int -> Maybe Int -> EmitState
          -> Either IRError (Maybe Int, EmitState)
jvpAddSub isSub outSh shA shB mDa mDb st =
  case (mDa, mDb) of
    (Just da, Just db) -> do
      (r, st1) <- emitOp (if isSub then IRSub da db else IRAdd da db) st
      Right (Just r, st1)
    (Just da, Nothing) -> do
      (r, st1) <- bcastIfNeeded shA outSh da st
      Right (Just r, st1)
    (Nothing, Just db) -> do
      (b1, st1) <- bcastIfNeeded shB outSh db st
      if isSub then do
        (r, st2) <- emitOp (IRNeg b1) st1
        Right (Just r, st2)
      else Right (Just b1, st1)
    (Nothing, Nothing) -> Right (Nothing, st)

jvpMul :: Int -> Int -> Maybe Int -> Maybe Int -> EmitState -> Either IRError (Maybe Int, EmitState)
jvpMul a b mDa mDb st =
  case (mDa, mDb) of
    (Just da, Just db) ->
      if a == b then do
        (t1, st1) <- emitOp (IRMul da b) st
        (r, st2) <- emitOp (IRAdd t1 t1) st1
        Right (Just r, st2)
      else do
        (t1, st1) <- emitOp (IRMul da b) st
        (t2, st2) <- emitOp (IRMul a db) st1
        (r, st3) <- emitOp (IRAdd t1 t2) st2
        Right (Just r, st3)
    (Just da, Nothing) -> do
      (r, st1) <- emitOp (IRMul da b) st
      Right (Just r, st1)
    (Nothing, Just db) -> do
      (r, st1) <- emitOp (IRMul a db) st
      Right (Just r, st1)
    (Nothing, Nothing) -> Right (Nothing, st)

jvpDiv :: Int -> Int -> Int -> Maybe Int -> Maybe Int -> EmitState -> Either IRError (Maybe Int, EmitState)
jvpDiv yRef _ b mDa mDb st =
  case (mDa, mDb) of
    (Just da, Just db) -> do
      (ydb, st1) <- emitOp (IRMul yRef db) st
      (num, st2) <- emitOp (IRSub da ydb) st1
      (r, st3) <- emitOp (IRDiv num b) st2
      Right (Just r, st3)
    (Just da, Nothing) -> do
      (r, st1) <- emitOp (IRDiv da b) st
      Right (Just r, st1)
    (Nothing, Just db) -> do
      (ydb, st1) <- emitOp (IRMul yRef db) st
      (nydb, st2) <- emitOp (IRNeg ydb) st1
      (r, st3) <- emitOp (IRDiv nydb b) st2
      Right (Just r, st3)
    (Nothing, Nothing) -> Right (Nothing, st)

jvpMatMul :: Int -> Int -> Maybe Int -> Maybe Int -> EmitState -> Either IRError (Maybe Int, EmitState)
jvpMatMul a b mDa mDb st =
  case (mDa, mDb) of
    (Just da, Just db) -> do
      (t1, st1) <- emitOp (IRMatMul da b) st
      (t2, st2) <- emitOp (IRMatMul a db) st1
      (r, st3) <- emitOp (IRAdd t1 t2) st2
      Right (Just r, st3)
    (Just da, Nothing) -> do
      (r, st1) <- emitOp (IRMatMul da b) st
      Right (Just r, st1)
    (Nothing, Just db) -> do
      (r, st1) <- emitOp (IRMatMul a db) st
      Right (Just r, st1)
    (Nothing, Nothing) -> Right (Nothing, st)

jvpInvTrig :: IROp -> [Int] -> Maybe Int -> EmitState -> Either IRError (Maybe Int, EmitState)
jvpInvTrig op outSh mDa st = case op of
  IRAsin a -> do
    (one, st1) <- emitOp (IRFill outSh 1.0) st
    (t1, st2) <- emitOp (IRSub one a) st1
    (t2, st3) <- emitOp (IRAdd one a) st2
    (prod, st4) <- emitOp (IRMul t1 t2) st3
    (rt, st5) <- emitOp (IRSqrt prod) st4
    (loc, st6) <- emitOp (IRDiv one rt) st5
    emitChainScale loc mDa st6
  IRAcos a -> do
    (one, st1) <- emitOp (IRFill outSh 1.0) st
    (t1, st2) <- emitOp (IRSub one a) st1
    (t2, st3) <- emitOp (IRAdd one a) st2
    (prod, st4) <- emitOp (IRMul t1 t2) st3
    (rt, st5) <- emitOp (IRSqrt prod) st4
    (nOne, st6) <- emitOp (IRFill outSh (-1.0)) st5
    (loc, st7) <- emitOp (IRDiv nOne rt) st6
    emitChainScale loc mDa st7
  IRAcosh a -> do
    (one, st1) <- emitOp (IRFill outSh 1.0) st
    (t1, st2) <- emitOp (IRSub a one) st1
    (t2, st3) <- emitOp (IRAdd a one) st2
    (r1, st4) <- emitOp (IRSqrt t1) st3
    (r2, st5) <- emitOp (IRSqrt t2) st4
    (q1, st6) <- emitOp (IRDiv one r1) st5
    (loc, st7) <- emitOp (IRDiv q1 r2) st6
    emitChainScale loc mDa st7
  IRAtanh a -> do
    (one, st1) <- emitOp (IRFill outSh 1.0) st
    (t1, st2) <- emitOp (IRSub one a) st1
    (t2, st3) <- emitOp (IRAdd one a) st2
    (prod, st4) <- emitOp (IRMul t1 t2) st3
    (loc, st5) <- emitOp (IRDiv one prod) st4
    emitChainScale loc mDa st5
  _ -> Left (IRUnsupportedOp 0 "unexpected op in jvpInvTrig")

jvpUnaryOp :: Int -> [Int] -> IROp -> [Maybe Int] -> EmitState -> Either IRError (Maybe Int, EmitState)
jvpUnaryOp i outSh op tanArr st =
  let tOf r = primPackedAt tanArr r
  in case op of
       IRNeg a ->
         case tOf a of
           Nothing -> Right (Nothing, st)
           Just da -> do (r, st1) <- emitOp (IRNeg da) st; Right (Just r, st1)
       IRAbs a -> do
         (dRef, st1) <- emitOp (IRSignNonZero a) st
         emitChainScale dRef (tOf a) st1
       IRSign a -> do
         (dRef, st1) <- emitOp (IRZeroNonZero a) st
         emitChainScale dRef (tOf a) st1
       IRExp a -> emitChainScale i (tOf a) st
       IRLog a ->
         case tOf a of
           Nothing -> Right (Nothing, st)
           Just da -> do (r, st1) <- emitOp (IRDiv da a) st; Right (Just r, st1)
       IRSin a -> emitUnaryKernelJVP IRCos a (tOf a) st
       IRCos a ->
         case tOf a of
           Nothing -> Right (Nothing, st)
           Just da -> do
             (sn, st1) <- emitOp (IRSin a) st
             (nsn, st2) <- emitOp (IRNeg sn) st1
             (r, st3) <- emitOp (IRMul nsn da) st2
             Right (Just r, st3)
       IRSqrt a -> do
         (half, st1) <- emitOp (IRFill outSh 0.5) st
         (loc, st2) <- emitOp (IRDiv half i) st1
         emitChainScale loc (tOf a) st2
       IRTanh a -> emitUnaryKernelJVP IRSech2 a (tOf a) st
       IRTan a ->
         case tOf a of
           Nothing -> Right (Nothing, st)
           Just da -> do
             (one, st1) <- emitOp (IRFill outSh 1.0) st
             (y2, st2) <- emitOp (IRMul i i) st1
             (sec2, st3) <- emitOp (IRAdd one y2) st2
             (r, st4) <- emitOp (IRMul sec2 da) st3
             Right (Just r, st4)
       IRAtan a -> emitUnaryKernelJVP IRInvOnePlusSq a (tOf a) st
       IRSinh a -> emitUnaryKernelJVP IRCosh a (tOf a) st
       IRCosh a -> emitUnaryKernelJVP IRSinh a (tOf a) st
       IRAsinh a -> emitUnaryKernelJVP IRInvHypot1 a (tOf a) st
       IRAsin a -> jvpInvTrig op outSh (tOf a) st
       IRAcos a -> jvpInvTrig op outSh (tOf a) st
       IRAcosh a -> jvpInvTrig op outSh (tOf a) st
       IRAtanh a -> jvpInvTrig op outSh (tOf a) st
       IRReshape ds a ->
         case tOf a of
           Nothing -> Right (Nothing, st)
           Just da -> do (r, st1) <- emitOp (IRReshape ds da) st; Right (Just r, st1)
       IRPermute perm a ->
         case tOf a of
           Nothing -> Right (Nothing, st)
           Just da -> do (r, st1) <- emitOp (IRPermute perm da) st; Right (Just r, st1)
       IRSlice start dims a ->
         case tOf a of
           Nothing -> Right (Nothing, st)
           Just da -> do (r, st1) <- emitOp (IRSlice start dims da) st; Right (Just r, st1)
       IRSumAxis axis a ->
         case tOf a of
           Nothing -> Right (Nothing, st)
           Just da -> do (r, st1) <- emitOp (IRSumAxis axis da) st; Right (Just r, st1)
       _ -> Left (IRUnsupportedOp i "unsupported primal op for JVP")

jvpStepNode :: V.Vector IRNode -> Int -> [Maybe Int] -> [Maybe Int] -> EmitState
            -> Either IRError (Maybe Int, [Maybe Int], EmitState)
jvpStepNode pNodes i tanArr seedCache st =
  let pn = pNodes V.! i
      outSh = irNodeShape pn
      shOf r = irNodeShape (pNodes V.! r)
      tOf r = primPackedAt tanArr r
  in case irNodeOp pn of
       IRPrimalIn k ->
         case primPackedAt seedCache k of
           Just r -> Right (Just r, seedCache, st)
           Nothing -> do
             (r, st1) <- emitOp (IRSeedIn k) st
             Right (Just r, primListPoke seedCache k (Just r), st1)
       IRConst _ -> Right (Nothing, seedCache, st)
       IRZeros _ -> Right (Nothing, seedCache, st)
       IRFill _ _ -> Right (Nothing, seedCache, st)
       IRAdd a b -> do
         (mT, st1) <- jvpAddSub False outSh (shOf a) (shOf b) (tOf a) (tOf b) st
         Right (mT, seedCache, st1)
       IRSub a b -> do
         (mT, st1) <- jvpAddSub True outSh (shOf a) (shOf b) (tOf a) (tOf b) st
         Right (mT, seedCache, st1)
       IRMul a b -> do
         (mT, st1) <- jvpMul a b (tOf a) (tOf b) st
         Right (mT, seedCache, st1)
       IRDiv a b -> do
         (mT, st1) <- jvpDiv i a b (tOf a) (tOf b) st
         Right (mT, seedCache, st1)
       IRMatMul a b -> do
         (mT, st1) <- jvpMatMul a b (tOf a) (tOf b) st
         Right (mT, seedCache, st1)
       op -> do
         (mT, st1) <- jvpUnaryOp i outSh op tanArr st
         Right (mT, seedCache, st1)

generateJVPFromPrimal :: DerivBudget -> [[Int]] -> [IROp] -> [Int] -> Either IRError DerivProgram
generateJVPFromPrimal budget pIns primalOps pOuts =
  case initEmitState budget pIns pIns of
    Left err -> Left err
    Right st0 ->
      case emitPrimalOps primalOps st0 of
        Left err -> Left err
        Right stP ->
          let pNodes = V.fromList (reverse (esNodesRev stP))
              pCount = V.length pNodes
              nIns = length pIns
              checkOuts pos rs =
                case rs of
                  [] -> Right ()
                  (r:rest) ->
                    if r < 0 || r >= pCount then Left (IRInvalidOutputRef "primal" pos r pCount)
                    else checkOuts (pos + 1) rest
              step i tanArr seedCache st =
                if i == pCount then Right (tanArr, st)
                else case jvpStepNode pNodes i tanArr seedCache st of
                       Left e -> Left e
                       Right (mT, sc1, st1) -> step (i + 1) (primListPoke tanArr i mT) sc1 st1
              collectDerivOuts rs tanArr st acc =
                case rs of
                  [] -> Right (reverse acc, st)
                  (r:rest) ->
                    case primPackedAt tanArr r of
                      Just tRef -> collectDerivOuts rest tanArr st (tRef : acc)
                      Nothing ->
                        case emitOp (IRZeros (irNodeShape (pNodes V.! r))) st of
                          Left e -> Left e
                          Right (zRef, st1) -> collectDerivOuts rest tanArr st1 (zRef : acc)
          in case checkOuts 0 pOuts of
               Left err -> Left err
               Right () ->
                 let stDeriv0 = stP { esPhaseDeriv = True }
                 in case step 0 (initMaybeArr pCount) (initMaybeArr nIns) stDeriv0 of
                      Left err -> Left err
                      Right (tanArr, st1) ->
                        case collectDerivOuts pOuts tanArr st1 [] of
                          Left err -> Left err
                          Right (dOuts, st2) -> finalizeProgram ProgJVP pOuts dOuts st2

-- VJP/Grad helpers (factored to keep per-function frames small at -O0)

vjpAddSub :: Bool -> [Int] -> [Int] -> [Int] -> Int -> Int -> Int -> [Maybe Int] -> EmitState
          -> Either IRError ([Maybe Int], EmitState)
vjpAddSub isSub outSh shA shB a b s adjArr st = do
  (cA, st1) <- reduceIfNeeded outSh shA s st
  (adj1, st2) <- accumAdjSlot adjArr a cA st1
  (sB, st3) <- if isSub then emitOp (IRNeg s) st2 else Right (s, st2)
  (cB, st4) <- reduceIfNeeded outSh shB sB st3
  accumAdjSlot adj1 b cB st4

vjpMul :: [Int] -> [Int] -> [Int] -> Int -> Int -> Int -> [Maybe Int] -> EmitState
       -> Either IRError ([Maybe Int], EmitState)
vjpMul outSh shA shB a b s adjArr st =
  if a == b then do
    (prod, st1) <- emitOp (IRMul s a) st
    (c, st2) <- reduceIfNeeded outSh shA prod st1
    (adj1, st3) <- accumAdjSlot adjArr a c st2
    accumAdjSlot adj1 a c st3
  else do
    (pA, st1) <- emitOp (IRMul s b) st
    (cA, st2) <- reduceIfNeeded outSh shA pA st1
    (adj1, st3) <- accumAdjSlot adjArr a cA st2
    (pB, st4) <- emitOp (IRMul s a) st3
    (cB, st5) <- reduceIfNeeded outSh shB pB st4
    accumAdjSlot adj1 b cB st5

vjpDiv :: Int -> [Int] -> [Int] -> [Int] -> Int -> Int -> Int -> [Maybe Int] -> EmitState
       -> Either IRError ([Maybe Int], EmitState)
vjpDiv yRef outSh shA shB a b s adjArr st = do
  (pA, st1) <- emitOp (IRDiv s b) st
  (cA, st2) <- reduceIfNeeded outSh shA pA st1
  (adj1, st3) <- accumAdjSlot adjArr a cA st2
  (sy, st4) <- emitOp (IRMul s yRef) st3
  (nsy, st5) <- emitOp (IRNeg sy) st4
  (pB, st6) <- emitOp (IRDiv nsy b) st5
  (cB, st7) <- reduceIfNeeded outSh shB pB st6
  accumAdjSlot adj1 b cB st7

vjpMatMul :: Int -> Int -> Int -> [Maybe Int] -> EmitState -> Either IRError ([Maybe Int], EmitState)
vjpMatMul a b s adjArr st = do
  (bT, st1) <- emitOp (IRPermute [1, 0] b) st
  (cA, st2) <- emitOp (IRMatMul s bT) st1
  (adj1, st3) <- accumAdjSlot adjArr a cA st2
  (aT, st4) <- if a == b then Right (bT, st3) else emitOp (IRPermute [1, 0] a) st3
  (cB, st5) <- emitOp (IRMatMul aT s) st4
  accumAdjSlot adj1 b cB st5

vjpInvTrig :: IROp -> [Int] -> Int -> [Maybe Int] -> EmitState -> Either IRError ([Maybe Int], EmitState)
vjpInvTrig op outSh s adjArr st = case op of
  IRAsin a -> do
    (one, st1) <- emitOp (IRFill outSh 1.0) st
    (t1, st2) <- emitOp (IRSub one a) st1
    (t2, st3) <- emitOp (IRAdd one a) st2
    (prod, st4) <- emitOp (IRMul t1 t2) st3
    (rt, st5) <- emitOp (IRSqrt prod) st4
    (c, st6) <- emitOp (IRDiv s rt) st5
    accumAdjSlot adjArr a c st6
  IRAcos a -> do
    (one, st1) <- emitOp (IRFill outSh 1.0) st
    (t1, st2) <- emitOp (IRSub one a) st1
    (t2, st3) <- emitOp (IRAdd one a) st2
    (prod, st4) <- emitOp (IRMul t1 t2) st3
    (rt, st5) <- emitOp (IRSqrt prod) st4
    (ns, st6) <- emitOp (IRNeg s) st5
    (c, st7) <- emitOp (IRDiv ns rt) st6
    accumAdjSlot adjArr a c st7
  IRAcosh a -> do
    (one, st1) <- emitOp (IRFill outSh 1.0) st
    (t1, st2) <- emitOp (IRSub a one) st1
    (t2, st3) <- emitOp (IRAdd a one) st2
    (r1, st4) <- emitOp (IRSqrt t1) st3
    (r2, st5) <- emitOp (IRSqrt t2) st4
    (q1, st6) <- emitOp (IRDiv s r1) st5
    (c, st7) <- emitOp (IRDiv q1 r2) st6
    accumAdjSlot adjArr a c st7
  IRAtanh a -> do
    (one, st1) <- emitOp (IRFill outSh 1.0) st
    (t1, st2) <- emitOp (IRSub one a) st1
    (t2, st3) <- emitOp (IRAdd one a) st2
    (prod, st4) <- emitOp (IRMul t1 t2) st3
    (c, st5) <- emitOp (IRDiv s prod) st4
    accumAdjSlot adjArr a c st5
  _ -> Left (IRUnsupportedOp 0 "unexpected op in vjpInvTrig")

vjpUnaryKernel :: (Int -> IROp) -> Int -> Int -> [Maybe Int] -> EmitState
               -> Either IRError ([Maybe Int], EmitState)
vjpUnaryKernel locOp a s adjArr st = do
  (d, st1) <- emitOp (locOp a) st
  (c, st2) <- emitOp (IRMul s d) st1
  accumAdjSlot adjArr a c st2

vjpUnaryAndStruct :: V.Vector IRNode -> Int -> [Int] -> IROp -> Int -> [Maybe Int] -> EmitState
                  -> Either IRError ([Maybe Int], EmitState)
vjpUnaryAndStruct pNodes i outSh op s adjArr st =
  let shOf r = irNodeShape (pNodes V.! r)
  in case op of
       IRNeg a -> do (c, st1) <- emitOp (IRNeg s) st; accumAdjSlot adjArr a c st1
       IRAbs a -> vjpUnaryKernel IRSignNonZero a s adjArr st
       IRSign a -> vjpUnaryKernel IRZeroNonZero a s adjArr st
       IRExp a -> do (c, st1) <- emitOp (IRMul s i) st; accumAdjSlot adjArr a c st1
       IRLog a -> do (c, st1) <- emitOp (IRDiv s a) st; accumAdjSlot adjArr a c st1
       IRSin a -> vjpUnaryKernel IRCos a s adjArr st
       IRCos a -> do
         (sn, st1) <- emitOp (IRSin a) st
         (nsn, st2) <- emitOp (IRNeg sn) st1
         (c, st3) <- emitOp (IRMul s nsn) st2
         accumAdjSlot adjArr a c st3
       IRSqrt a -> do
         (half, st1) <- emitOp (IRFill outSh 0.5) st
         (d, st2) <- emitOp (IRDiv half i) st1
         (c, st3) <- emitOp (IRMul s d) st2
         accumAdjSlot adjArr a c st3
       IRTanh a -> vjpUnaryKernel IRSech2 a s adjArr st
       IRTan a -> do
         (one, st1) <- emitOp (IRFill outSh 1.0) st
         (y2, st2) <- emitOp (IRMul i i) st1
         (sec2, st3) <- emitOp (IRAdd one y2) st2
         (c, st4) <- emitOp (IRMul s sec2) st3
         accumAdjSlot adjArr a c st4
       IRAtan a -> vjpUnaryKernel IRInvOnePlusSq a s adjArr st
       IRSinh a -> vjpUnaryKernel IRCosh a s adjArr st
       IRCosh a -> vjpUnaryKernel IRSinh a s adjArr st
       IRAsinh a -> vjpUnaryKernel IRInvHypot1 a s adjArr st
       IRAsin _ -> vjpInvTrig op outSh s adjArr st
       IRAcos _ -> vjpInvTrig op outSh s adjArr st
       IRAcosh _ -> vjpInvTrig op outSh s adjArr st
       IRAtanh _ -> vjpInvTrig op outSh s adjArr st
       IRReshape _ a -> do
         (c, st1) <- emitOp (IRReshape (shOf a) s) st
         accumAdjSlot adjArr a c st1
       IRPermute perm a -> do
         (c, st1) <- emitOp (IRPermute (invPerm perm) s) st
         accumAdjSlot adjArr a c st1
       IRSlice start _ a ->
         case primPackedAt adjArr a of
           Nothing -> do
             (zRef, st1) <- emitOp (IRZeros (shOf a)) st
             (uRef, st2) <- emitOp (IRSliceAdd start zRef s) st1
             Right (primListPoke adjArr a (Just uRef), st2)
           Just cur -> do
             (uRef, st1) <- emitOp (IRSliceAdd start cur s) st
             Right (primListPoke adjArr a (Just uRef), st1)
       IRSumAxis axis a -> do
         (c, st1) <- emitOp (IRExpandAxis axis ((shOf a) !! axis) s) st
         accumAdjSlot adjArr a c st1
       _ -> Left (IRUnsupportedOp i "unsupported primal op for VJP")

vjpStepNode :: V.Vector IRNode -> Int -> Int -> [Maybe Int] -> [Maybe Int] -> EmitState
            -> Either IRError ([Maybe Int], [Maybe Int], EmitState)
vjpStepNode pNodes i s adjArr inArr st =
  let pn = pNodes V.! i
      outSh = irNodeShape pn
      shOf r = irNodeShape (pNodes V.! r)
  in case irNodeOp pn of
       IRPrimalIn k -> do
         (in1, st1) <- accumAdjSlot inArr k s st
         Right (adjArr, in1, st1)
       IRConst _ -> Right (adjArr, inArr, st)
       IRZeros _ -> Right (adjArr, inArr, st)
       IRFill _ _ -> Right (adjArr, inArr, st)
       IRAdd a b -> do
         (adj1, st1) <- vjpAddSub False outSh (shOf a) (shOf b) a b s adjArr st
         Right (adj1, inArr, st1)
       IRSub a b -> do
         (adj1, st1) <- vjpAddSub True outSh (shOf a) (shOf b) a b s adjArr st
         Right (adj1, inArr, st1)
       IRMul a b -> do
         (adj1, st1) <- vjpMul outSh (shOf a) (shOf b) a b s adjArr st
         Right (adj1, inArr, st1)
       IRDiv a b -> do
         (adj1, st1) <- vjpDiv i outSh (shOf a) (shOf b) a b s adjArr st
         Right (adj1, inArr, st1)
       IRMatMul a b -> do
         (adj1, st1) <- vjpMatMul a b s adjArr st
         Right (adj1, inArr, st1)
       op -> do
         (adj1, st1) <- vjpUnaryAndStruct pNodes i outSh op s adjArr st
         Right (adj1, inArr, st1)

generateVJPFromPrimal :: DerivBudget -> ProgramKind -> [[Int]] -> [IROp] -> [Int]
                      -> Either IRError DerivProgram
generateVJPFromPrimal budget kind pIns primalOps pOuts =
  case initEmitState budget pIns [] of
    Left err -> Left err
    Right stProbe ->
      case emitPrimalOps primalOps stProbe of
        Left err -> Left err
        Right stP0 ->
          let pNodes = V.fromList (reverse (esNodesRev stP0))
              pCount = V.length pNodes
              nIns = length pIns
              getOutShapes pos rs acc =
                case rs of
                  [] -> Right (reverse acc)
                  (r:rest) ->
                    if r < 0 || r >= pCount then Left (IRInvalidOutputRef "primal" pos r pCount)
                    else getOutShapes (pos + 1) rest (irNodeShape (pNodes V.! r) : acc)
          in case getOutShapes 0 pOuts [] of
               Left err -> Left err
               Right outShapes ->
                 let checkGrad =
                       if kind == ProgGrad then
                         case outShapes of
                           [sh] -> if null sh then Right [] else Left (IRNonScalarOutput 0 sh)
                           _ -> Left (IRWrongSeedCount 1 (length outShapes))
                       else Right outShapes
                 in case checkGrad of
                      Left err -> Left err
                      Right seedShapes ->
                        let stDeriv0 = stP0 { esSeedInputs = V.fromList seedShapes, esPhaseDeriv = True }
                            seedOutputs j rs adjArr st =
                              case rs of
                                [] -> Right (adjArr, st)
                                (r:rest) ->
                                  let seedOp = if kind == ProgGrad then IRFill [] 1.0 else IRSeedIn j
                                  in case emitOp seedOp st of
                                       Left e -> Left e
                                       Right (sRef, st1) ->
                                         case accumAdjSlot adjArr r sRef st1 of
                                           Left e -> Left e
                                           Right (adj1, st2) -> seedOutputs (j + 1) rest adj1 st2
                            revStep i adjArr inArr st =
                              if i < 0 then Right (inArr, st)
                              else case primPackedAt adjArr i of
                                Nothing -> revStep (i - 1) adjArr inArr st
                                Just s ->
                                  case vjpStepNode pNodes i s adjArr inArr st of
                                    Left e -> Left e
                                    Right (adj1, in1, st1) -> revStep (i - 1) adj1 in1 st1
                            collectInGrads k inArr st acc =
                              if k == nIns then Right (reverse acc, st)
                              else case primPackedAt inArr k of
                                Just gRef -> collectInGrads (k + 1) inArr st (gRef : acc)
                                Nothing ->
                                  case emitOp (IRZeros (esPrimalInputs st V.! k)) st of
                                    Left e -> Left e
                                    Right (zRef, st1) -> collectInGrads (k + 1) inArr st1 (zRef : acc)
                        in case seedOutputs 0 pOuts (initMaybeArr pCount) stDeriv0 of
                             Left err -> Left err
                             Right (adj1, st1) ->
                               case revStep (pCount - 1) adj1 (initMaybeArr nIns) st1 of
                                 Left err -> Left err
                                 Right (inArr1, st2) ->
                                   case collectInGrads 0 inArr1 st2 [] of
                                     Left err -> Left err
                                     Right (dOuts, st3) -> finalizeProgram kind pOuts dOuts st3

-- =========================================================================
-- Public Builders (Tensor Graphs and Scalar Tapes / Traced Expressions)
-- =========================================================================

buildPrimalProgram :: DerivBudget -> TA.Graph -> Either IRError DerivProgram
buildPrimalProgram budget g =
  compileIRProgram budget ProgPrimal (TA.graphInputShapes g) []
    (map tensorOpToIR (TA.graphNodeOps g)) (TA.graphOutputs g) []

buildJVPProgram :: DerivBudget -> TA.Graph -> Either IRError DerivProgram
buildJVPProgram budget g =
  generateJVPFromPrimal budget (TA.graphInputShapes g)
    (map tensorOpToIR (TA.graphNodeOps g)) (TA.graphOutputs g)

buildVJPProgram :: DerivBudget -> TA.Graph -> Either IRError DerivProgram
buildVJPProgram budget g =
  generateVJPFromPrimal budget ProgVJP (TA.graphInputShapes g)
    (map tensorOpToIR (TA.graphNodeOps g)) (TA.graphOutputs g)

buildGradProgram :: DerivBudget -> TA.Graph -> Either IRError DerivProgram
buildGradProgram budget g =
  generateVJPFromPrimal budget ProgGrad (TA.graphInputShapes g)
    (map tensorOpToIR (TA.graphNodeOps g)) (TA.graphOutputs g)

buildScalarPrimalProgram :: DerivBudget -> Int -> [R.Node] -> [Int] -> Either IRError DerivProgram
buildScalarPrimalProgram budget nIns nodes outs =
  if nIns < 0 then Left (IRInvalidBudget "input count must be nonnegative")
  else compileIRProgram budget ProgPrimal (replicate nIns []) [] (map scalarNodeToIR nodes) outs []

buildScalarJVPProgram :: DerivBudget -> Int -> [R.Node] -> [Int] -> Either IRError DerivProgram
buildScalarJVPProgram budget nIns nodes outs =
  if nIns < 0 then Left (IRInvalidBudget "input count must be nonnegative")
  else generateJVPFromPrimal budget (replicate nIns []) (map scalarNodeToIR nodes) outs

buildScalarVJPProgram :: DerivBudget -> Int -> [R.Node] -> [Int] -> Either IRError DerivProgram
buildScalarVJPProgram budget nIns nodes outs =
  if nIns < 0 then Left (IRInvalidBudget "input count must be nonnegative")
  else generateVJPFromPrimal budget ProgVJP (replicate nIns []) (map scalarNodeToIR nodes) outs

buildScalarGradProgram :: DerivBudget -> Int -> [R.Node] -> Int -> Either IRError DerivProgram
buildScalarGradProgram budget nIns nodes outRef =
  if nIns < 0 then Left (IRInvalidBudget "input count must be nonnegative")
  else generateVJPFromPrimal budget ProgGrad (replicate nIns []) (map scalarNodeToIR nodes) [outRef]

compileScalarGrad :: DerivBudget -> Int -> ([R.Expr] -> R.Expr) -> Either IRError DerivProgram
compileScalarGrad budget nIns f =
  case validateDerivBudget budget of
    Left err -> Left err
    Right () ->
      if nIns < 0 then Left (IRInvalidBudget "input count must be nonnegative")
      else case R.compileFunction nIns (derivMaxPrimalNodes budget) f of
             Nothing -> Left (IRTraceFailed "scalar expression trace failed or exceeded primal budget")
             Just tape ->
               let ns = R.tapeNodes tape
               in buildScalarGradProgram budget (R.tapeInputs tape) ns (length ns - 1)

compileScalarJVP :: DerivBudget -> Int -> ([R.Expr] -> [R.Expr]) -> Either IRError DerivProgram
compileScalarJVP budget nIns f =
  case validateDerivBudget budget of
    Left err -> Left err
    Right () ->
      if nIns < 0 then Left (IRInvalidBudget "input count must be nonnegative")
      else case R.traceFunctions nIns (derivMaxPrimalNodes budget) f of
             Nothing -> Left (IRTraceFailed "scalar multi-output trace failed or exceeded primal budget")
             Just (ns, outs) -> buildScalarJVPProgram budget nIns ns outs

compileScalarVJP :: DerivBudget -> Int -> ([R.Expr] -> [R.Expr]) -> Either IRError DerivProgram
compileScalarVJP budget nIns f =
  case validateDerivBudget budget of
    Left err -> Left err
    Right () ->
      if nIns < 0 then Left (IRInvalidBudget "input count must be nonnegative")
      else case R.traceFunctions nIns (derivMaxPrimalNodes budget) f of
             Nothing -> Left (IRTraceFailed "scalar multi-output trace failed or exceeded primal budget")
             Just (ns, outs) -> buildScalarVJPProgram budget nIns ns outs

-- =========================================================================
-- Inspection Accessors
-- =========================================================================

programKind :: DerivProgram -> ProgramKind
programKind = dpKind

programPrimalInputShapes :: DerivProgram -> [[Int]]
programPrimalInputShapes p = V.toList (dpPrimalInputs p)

programSeedInputShapes :: DerivProgram -> [[Int]]
programSeedInputShapes p = V.toList (dpSeedInputs p)

programNodes :: DerivProgram -> [IRNode]
programNodes p = V.toList (dpNodes p)

programNodeCount :: DerivProgram -> Int
programNodeCount p = V.length (dpNodes p)

programPrimalNodeCount :: DerivProgram -> Int
programPrimalNodeCount = dpPrimalCount

programDerivNodeCount :: DerivProgram -> Int
programDerivNodeCount p = V.length (dpNodes p) - dpPrimalCount p

programPrimalOutputs :: DerivProgram -> [Int]
programPrimalOutputs p = V.toList (dpPrimalOuts p)

programDerivOutputs :: DerivProgram -> [Int]
programDerivOutputs p = V.toList (dpDerivOuts p)

programPrimalOutputShapes :: DerivProgram -> [[Int]]
programPrimalOutputShapes p =
  let outs = dpPrimalOuts p
      ns = dpNodes p
      m = V.length outs
      go i acc = if i < 0 then acc else go (i - 1) (irNodeShape (ns V.! (outs V.! i)) : acc)
  in go (m - 1) []

programDerivOutputShapes :: DerivProgram -> [[Int]]
programDerivOutputShapes p =
  let outs = dpDerivOuts p
      ns = dpNodes p
      m = V.length outs
      go i acc = if i < 0 then acc else go (i - 1) (irNodeShape (ns V.! (outs V.! i)) : acc)
  in go (m - 1) []

-- =========================================================================
-- Deterministic Text Dump (`fasths-deriv-ir v1`, matching build/ir.txt)
-- =========================================================================

hexNibble :: Int -> Char
hexNibble n =
  if n < 10 then toEnum (48 + n) else toEnum (87 + n)

hex64 :: Int -> Str
hex64 w =
  let go k acc =
        if k < 0 then strFromChars acc
        else let nib = andI (shrI w (60 - 4 * k)) 15
             in go (k - 1) (hexNibble nib : acc)
  in "0x" <> go 15 []

bF64Lit :: Double -> B.Builder
bF64Lit x =
  B.bytes "f64(" <> B.bytes (hex64 (f64ToBits x)) <> B.bytes ", " <> B.bytes (showDouble x) <> B.char ')'

bIntList :: [Int] -> B.Builder
bIntList ds =
  let go xs first acc =
        case xs of
          [] -> acc <> B.char ']'
          (d:rest) ->
            let sep = if first then B.empty else B.char ','
            in go rest False (acc <> sep <> B.decimal d)
  in go ds True (B.char '[')

bShapeType :: [Int] -> B.Builder
bShapeType ds = B.bytes "f64" <> bIntList ds

bRef :: Int -> B.Builder
bRef r = B.char '%' <> B.decimal r

bRefList :: V.Vector Int -> B.Builder
bRefList rs =
  let n = V.length rs
      go i acc =
        if i == n then acc <> B.char ']'
        else let sep = if i == 0 then B.empty else B.bytes ", "
             in go (i + 1) (acc <> sep <> bRef (rs V.! i))
  in go 0 (B.char '[')

bConstVals :: V.Vector Double -> B.Builder
bConstVals v =
  let n = V.length v
      go i acc =
        if i == n then acc <> B.char ']'
        else let sep = if i == 0 then B.empty else B.bytes ", "
             in go (i + 1) (acc <> sep <> bF64Lit (v V.! i))
  in go 0 (B.char '[')

bKind :: ProgramKind -> B.Builder
bKind k = case k of
  ProgPrimal -> B.bytes "primal"
  ProgJVP -> B.bytes "jvp"
  ProgVJP -> B.bytes "vjp"
  ProgGrad -> B.bytes "grad"

bOp :: IROp -> B.Builder
bOp op = case op of
  IRPrimalIn k -> B.bytes "primal_in " <> B.decimal k
  IRSeedIn k -> B.bytes "seed_in " <> B.decimal k
  IRConst t -> B.bytes "const " <> bConstVals (tensorVec t)
  IRZeros _ -> B.bytes "zeros"
  IRFill _ x -> B.bytes "fill " <> bF64Lit x
  IRAdd a b -> B.bytes "add " <> bRef a <> B.char ' ' <> bRef b
  IRSub a b -> B.bytes "sub " <> bRef a <> B.char ' ' <> bRef b
  IRMul a b -> B.bytes "mul " <> bRef a <> B.char ' ' <> bRef b
  IRDiv a b -> B.bytes "div " <> bRef a <> B.char ' ' <> bRef b
  IRNeg a -> B.bytes "neg " <> bRef a
  IRAbs a -> B.bytes "abs " <> bRef a
  IRSign a -> B.bytes "sign " <> bRef a
  IRExp a -> B.bytes "exp " <> bRef a
  IRLog a -> B.bytes "log " <> bRef a
  IRSin a -> B.bytes "sin " <> bRef a
  IRCos a -> B.bytes "cos " <> bRef a
  IRSqrt a -> B.bytes "sqrt " <> bRef a
  IRTanh a -> B.bytes "tanh " <> bRef a
  IRTan a -> B.bytes "tan " <> bRef a
  IRAsin a -> B.bytes "asin " <> bRef a
  IRAcos a -> B.bytes "acos " <> bRef a
  IRAtan a -> B.bytes "atan " <> bRef a
  IRSinh a -> B.bytes "sinh " <> bRef a
  IRCosh a -> B.bytes "cosh " <> bRef a
  IRAsinh a -> B.bytes "asinh " <> bRef a
  IRAcosh a -> B.bytes "acosh " <> bRef a
  IRAtanh a -> B.bytes "atanh " <> bRef a
  IRSignNonZero a -> B.bytes "sign_nz " <> bRef a
  IRZeroNonZero a -> B.bytes "zero_nz " <> bRef a
  IRSech2 a -> B.bytes "sech2 " <> bRef a
  IRInvOnePlusSq a -> B.bytes "inv_one_plus_sq " <> bRef a
  IRInvHypot1 a -> B.bytes "inv_hypot1 " <> bRef a
  IRReshape ds a -> B.bytes "reshape " <> bIntList ds <> B.char ' ' <> bRef a
  IRPermute p a -> B.bytes "permute " <> bIntList p <> B.char ' ' <> bRef a
  IRSlice s d a -> B.bytes "slice start=" <> bIntList s <> B.bytes " dims=" <> bIntList d <> B.char ' ' <> bRef a
  IRSliceAdd s b p -> B.bytes "slice_add start=" <> bIntList s <> B.char ' ' <> bRef b <> B.char ' ' <> bRef p
  IRSumAxis ax a -> B.bytes "sum_axis " <> B.decimal ax <> B.char ' ' <> bRef a
  IRExpandAxis ax ext a -> B.bytes "expand_axis axis=" <> B.decimal ax <> B.bytes " extent=" <> B.decimal ext <> B.char ' ' <> bRef a
  IRBroadcastTo ds a -> B.bytes "broadcast_to " <> bIntList ds <> B.char ' ' <> bRef a
  IRReduceBroadcast ds a -> B.bytes "reduce_broadcast " <> bIntList ds <> B.char ' ' <> bRef a
  IRMatMul a b -> B.bytes "matmul " <> bRef a <> B.char ' ' <> bRef b

dumpProgram :: DerivProgram -> Str
dumpProgram p =
  let pIns = dpPrimalInputs p
      sIns = dpSeedInputs p
      ns = dpNodes p
      nP = V.length pIns
      nS = V.length sIns
      nN = V.length ns
      emitDecls prefix vec len =
        let go i acc =
              if i == len then acc
              else let sh = vec V.! i
                       el = shapeElemsFast sh
                       line = B.bytes prefix <> B.decimal i <> B.bytes " : " <> bShapeType sh
                              <> B.bytes " (elems=" <> B.decimal el <> B.bytes ")\n"
                   in go (i + 1) (acc <> line)
        in go 0 B.empty
      emitNodes =
        let go i acc =
              if i == nN then acc
              else let nd = ns V.! i
                       line = B.bytes "  " <> bRef (irNodeId nd) <> B.bytes " : "
                              <> bShapeType (irNodeShape nd) <> B.bytes " = "
                              <> bOp (irNodeOp nd) <> B.char '\n'
                   in go (i + 1) (acc <> line)
        in go 0 B.empty
      doc = B.bytes "fasths-deriv-ir v1\n"
         <> B.bytes "kind " <> bKind (dpKind p) <> B.char '\n'
         <> B.bytes "primal_inputs " <> B.decimal nP <> B.char '\n'
         <> emitDecls "  in " pIns nP
         <> B.bytes "seed_inputs " <> B.decimal nS <> B.char '\n'
         <> emitDecls "  seed " sIns nS
         <> B.bytes "nodes " <> B.decimal nN <> B.char '\n'
         <> emitNodes
         <> B.bytes "primal_outputs " <> bRefList (dpPrimalOuts p) <> B.char '\n'
         <> B.bytes "deriv_outputs " <> bRefList (dpDerivOuts p) <> B.char '\n'
         <> B.bytes "end\n"
  in B.build doc

-- =========================================================================
-- Reference Interpreter Kernels (Simple, Exact Domain & Error Behavior)
-- =========================================================================

broadcastBinOp :: (Double -> Double -> Double)
               -> [Int] -> V.Vector Double
               -> [Int] -> V.Vector Double
               -> [Int] -> Int
               -> V.Vector Double
broadcastBinOp f shA va shB vb shOut outElems =
  if outElems == 0 then V.fromList []
  else if shA == shOut && shB == shOut then
    V.generate outElems (\i -> f (va V.! i) (vb V.! i))
  else
    let r = length shOut
        outSt = packIntList (rowStrides shOut)
        aSt = packIntList (mappedBroadcastStrides shOut shA)
        bSt = packIntList (mappedBroadcastStrides shOut shB)
        elemAt idx =
          let loop k remI iA iB =
                if k == r then f (va V.! iA) (vb V.! iB)
                else let st = primPackedAt outSt k
                         c = quot remI st
                         rem1 = rem remI st
                     in loop (k + 1) rem1 (iA + c * primPackedAt aSt k) (iB + c * primPackedAt bSt k)
          in loop 0 idx 0 0
    in V.generate outElems elemAt

broadcastDivChecked :: Int -> [Int] -> V.Vector Double -> [Int] -> V.Vector Double
                    -> [Int] -> Int -> Either IRError (V.Vector Double)
broadcastDivChecked nodeId shA va shB vb shOut outElems =
  if outElems == 0 then Right (V.fromList [])
  else if shA == shOut && shB == shOut then
    let go i buf =
          if i == outElems then Right (V.fromList buf)
          else let d = vb V.! i
               in if d == 0.0 then Left (IRDomainError nodeId "div" i)
                  else let q = (va V.! i) / d
                       in if finite q then go (i + 1) (primListPoke buf i q)
                          else Left (IRNonFiniteValue nodeId i)
    in go 0 (primListAlloc outElems)
  else
    let r = length shOut
        outSt = packIntList (rowStrides shOut)
        aSt = packIntList (mappedBroadcastStrides shOut shA)
        bSt = packIntList (mappedBroadcastStrides shOut shB)
        mapPair idx =
          let loop k remI iA iB =
                if k == r then (iA, iB)
                else let st = primPackedAt outSt k
                         c = quot remI st
                         rem1 = rem remI st
                     in loop (k + 1) rem1 (iA + c * primPackedAt aSt k) (iB + c * primPackedAt bSt k)
          in loop 0 idx 0 0
        go i buf =
          if i == outElems then Right (V.fromList buf)
          else let (iA, iB) = mapPair i
                   d = vb V.! iB
               in if d == 0.0 then Left (IRDomainError nodeId "div" i)
                  else let q = (va V.! iA) / d
                       in if finite q then go (i + 1) (primListPoke buf i q)
                          else Left (IRNonFiniteValue nodeId i)
    in go 0 (primListAlloc outElems)

evalUnaryChecked :: Int -> Str -> (Double -> Bool) -> (Double -> Double)
                 -> V.Vector Double -> Either IRError (V.Vector Double)
evalUnaryChecked nodeId opName inDom f v =
  let n = V.length v
      go i buf =
        if i == n then Right (V.fromList buf)
        else let x = v V.! i
             in if not (inDom x) then Left (IRDomainError nodeId opName i)
                else let y = f x
                     in if finite y then go (i + 1) (primListPoke buf i y)
                        else Left (IRNonFiniteValue nodeId i)
  in if n == 0 then Right (V.fromList [])
     else go 0 (primListAlloc n)

sech2Scalar :: Double -> Double
sech2Scalar x =
  if abs x < 1.0 then
    let y = tanh x in (1.0 - y) * (1.0 + y)
  else
    let z = exp (negate (abs x))
        w = (2.0 * z) / (1.0 + z * z)
    in w * w

invOnePlusSqScalar :: Double -> Double
invOnePlusSqScalar x =
  if abs x <= 1.0 then 1.0 / (1.0 + x * x)
  else let r = 1.0 / x in (r * r) / (1.0 + r * r)

invHypot1Scalar :: Double -> Double
invHypot1Scalar x =
  let ax = abs x
  in if ax <= 1.0 then 1.0 / hypot 1.0 x
     else let r = 1.0 / ax in r / sqrt (1.0 + r * r)

broadcastToVec :: [Int] -> [Int] -> V.Vector Double -> V.Vector Double
broadcastToVec srcSh dstSh srcV =
  let dstElems = shapeElemsFast dstSh
  in if dstElems == 0 then V.fromList []
     else if srcSh == dstSh then srcV
     else
       let r = length dstSh
           dstSt = packIntList (rowStrides dstSh)
           srcMapSt = packIntList (mappedBroadcastStrides dstSh srcSh)
           elemAt idx =
             let loop k remI acc =
                   if k == r then srcV V.! acc
                   else let st = primPackedAt dstSt k
                            c = quot remI st
                            rem1 = rem remI st
                        in loop (k + 1) rem1 (acc + c * primPackedAt srcMapSt k)
             in loop 0 idx 0
       in V.generate dstElems elemAt

reduceBroadcastVec :: [Int] -> [Int] -> V.Vector Double -> V.Vector Double
reduceBroadcastVec srcSh dstSh srcV =
  let dstElems = shapeElemsFast dstSh
      srcElems = V.length srcV
  in if dstElems == 0 then V.fromList []
     else if srcSh == dstSh then srcV
     else if srcElems == 0 then zerosVec dstElems
     else
       let r = length srcSh
           srcSt = packIntList (rowStrides srcSh)
           dstMapSt = packIntList (mappedBroadcastStrides srcSh dstSh)
           mapIdx idx =
             let loop k remI acc =
                   if k == r then acc
                   else let st = primPackedAt srcSt k
                            c = quot remI st
                            rem1 = rem remI st
                        in loop (k + 1) rem1 (acc + c * primPackedAt dstMapSt k)
             in loop 0 idx 0
           go i buf =
             if i == srcElems then V.fromList buf
             else let d = mapIdx i
                  in go (i + 1) (primListPoke buf d (primPackedAt buf d + (srcV V.! i)))
       in go 0 (zerosBuf dstElems)

permuteVec :: [Int] -> [Int] -> [Int] -> V.Vector Double -> V.Vector Double
permuteVec srcSh perm outSh srcV =
  let outElems = V.length srcV
  in if outElems == 0 then V.fromList []
     else
       let r = length outSh
           srcSt = packIntList (rowStrides srcSh)
           outSt = packIntList (rowStrides outSh)
           mappedSt = packIntList (map (\p -> primPackedAt srcSt p) perm)
           elemAt idx =
             let loop k remI acc =
                   if k == r then srcV V.! acc
                   else let st = primPackedAt outSt k
                            c = quot remI st
                            rem1 = rem remI st
                        in loop (k + 1) rem1 (acc + c * primPackedAt mappedSt k)
             in loop 0 idx 0
       in V.generate outElems elemAt

sliceVec :: [Int] -> [Int] -> [Int] -> V.Vector Double -> V.Vector Double
sliceVec srcSh start dims srcV =
  let outElems = shapeElemsFast dims
  in if outElems == 0 then V.fromList []
     else
       let r = length dims
           srcStL = rowStrides srcSh
           srcSt = packIntList srcStL
           outSt = packIntList (rowStrides dims)
           baseOff = foldl (+) 0 (zipWith (*) start srcStL)
           elemAt idx =
             let loop k remI acc =
                   if k == r then srcV V.! acc
                   else let st = primPackedAt outSt k
                            c = quot remI st
                            rem1 = rem remI st
                        in loop (k + 1) rem1 (acc + c * primPackedAt srcSt k)
             in loop 0 idx baseOff
       in V.generate outElems elemAt

sliceAddVec :: [Int] -> [Int] -> [Int] -> V.Vector Double -> V.Vector Double -> V.Vector Double
sliceAddVec dstSh start patchSh baseV patchV =
  let patchElems = V.length patchV
  in if patchElems == 0 then baseV
     else
       let r = length patchSh
           dstStL = rowStrides dstSh
           dstSt = packIntList dstStL
           patchSt = packIntList (rowStrides patchSh)
           baseOff = foldl (+) 0 (zipWith (*) start dstStL)
           mapIdx idx =
             let loop k remI acc =
                   if k == r then acc
                   else let st = primPackedAt patchSt k
                            c = quot remI st
                            rem1 = rem remI st
                        in loop (k + 1) rem1 (acc + c * primPackedAt dstSt k)
             in loop 0 idx baseOff
           go i buf =
             if i == patchElems then V.fromList buf
             else let d = mapIdx i
                  in go (i + 1) (primListPoke buf d (primPackedAt buf d + (patchV V.! i)))
       in go 0 (copyVecToBuf baseV)

sumAxisVec :: [Int] -> Int -> V.Vector Double -> V.Vector Double
sumAxisVec srcSh axis srcV =
  let outer = foldl (*) 1 (take axis srcSh)
      axisLen = srcSh !! axis
      inner = foldl (*) 1 (drop (axis + 1) srcSh)
      outElems = outer * inner
  in if outElems == 0 then V.fromList []
     else if axisLen == 0 then zerosVec outElems
     else
       let block = axisLen * inner
           elemAt outIdx =
             let o = quot outIdx inner
                 i = rem outIdx inner
                 base = o * block + i
                 loop k acc =
                   if k == axisLen then acc
                   else loop (k + 1) (acc + (srcV V.! (base + k * inner)))
             in loop 0 0.0
       in V.generate outElems elemAt

expandAxisVec :: [Int] -> Int -> Int -> V.Vector Double -> V.Vector Double
expandAxisVec srcSh axis extent srcV =
  let outer = foldl (*) 1 (take axis srcSh)
      inner = foldl (*) 1 (drop axis srcSh)
      outElems = outer * extent * inner
  in if outElems == 0 then V.fromList []
     else
       let elemAt outIdx =
             let i = rem outIdx inner
                 t = quot outIdx inner
                 o = quot t extent
             in srcV V.! (o * inner + i)
       in V.generate outElems elemAt

matmulVec :: Int -> Int -> Int -> V.Vector Double -> V.Vector Double -> V.Vector Double
matmulVec m k n va vb =
  if m == 0 || n == 0 then V.fromList []
  else if k == 0 then zerosVec (m * n)
  else
    let ma = M.generate m k (\i p -> va V.! (i * k + p))
        mb = M.generate k n (\p j -> vb V.! (p * n + j))
        mc = M.multiply ma mb
    in V.generate (m * n) (\idx -> M.at mc (quot idx n) (rem idx n))

-- =========================================================================
-- Reference Interpreter
-- =========================================================================

validateBoundArgs :: Str -> Bool -> V.Vector [Int] -> [T.Tensor Double]
                  -> Either IRError (V.Vector (V.Vector Double))
validateBoundArgs label isSeed expectedShapes args =
  let expected = V.length expectedShapes
      actual = length args
      go i ts buf =
        case ts of
          [] -> Right (V.fromList buf)
          (t:rest) ->
            let expSh = expectedShapes V.! i
                actSh = T.shape t
            in if actSh /= expSh then
                 Left (if isSeed then IRSeedShapeMismatch i expSh actSh
                       else IRInputShapeMismatch i expSh actSh)
               else
                 let v = tensorVec t
                     bad = firstNonFinite v
                 in if bad >= 0 then Left (IRNonFiniteInput label i bad)
                    else go (i + 1) rest (primListPoke buf i v)
  in if actual /= expected then
       Left (if isSeed then IRWrongSeedCount expected actual
             else IRWrongInputCount expected actual)
     else if expected == 0 then Right (V.fromList [])
     else go 0 args (primListAlloc expected)

extractOutList :: V.Vector IRNode -> V.Vector Int -> [V.Vector Double] -> [T.Tensor Double]
extractOutList ns outs buf =
  let m = V.length outs
      go i acc =
        if i < 0 then acc
        else let r = outs V.! i
                 sh = irNodeShape (ns V.! r)
             in go (i - 1) (wrapTensor sh (primPackedAt buf r) : acc)
  in go (m - 1) []

evalNodeUnary :: Int -> IROp -> [V.Vector Double] -> Either IRError (V.Vector Double)
evalNodeUnary idx op buf =
  let at r = primPackedAt buf r
  in case op of
       IRNeg a -> evalUnaryChecked idx "neg" (\_ -> True) negate (at a)
       IRAbs a -> evalUnaryChecked idx "abs" (\_ -> True) abs (at a)
       IRSign a -> evalUnaryChecked idx "sign" (\_ -> True) signum (at a)
       IRExp a -> evalUnaryChecked idx "exp" (\_ -> True) exp (at a)
       IRLog a -> evalUnaryChecked idx "log" (\x -> x > 0.0) log (at a)
       IRSin a -> evalUnaryChecked idx "sin" (\_ -> True) sin (at a)
       IRCos a -> evalUnaryChecked idx "cos" (\_ -> True) cos (at a)
       IRSqrt a -> evalUnaryChecked idx "sqrt" (\x -> x >= 0.0) sqrt (at a)
       IRTanh a -> evalUnaryChecked idx "tanh" (\_ -> True) tanh (at a)
       IRTan a -> evalUnaryChecked idx "tan" (\_ -> True) tan (at a)
       IRAsin a -> evalUnaryChecked idx "asin" (\x -> abs x <= 1.0) asinNonRec (at a)
       IRAcos a -> evalUnaryChecked idx "acos" (\x -> abs x <= 1.0) acosNonRec (at a)
       IRAtan a -> evalUnaryChecked idx "atan" (\_ -> True) atanNonRec (at a)
       IRSinh a -> evalUnaryChecked idx "sinh" (\_ -> True) sinh (at a)
       IRCosh a -> evalUnaryChecked idx "cosh" (\_ -> True) cosh (at a)
       IRAsinh a -> evalUnaryChecked idx "asinh" (\_ -> True) asinh (at a)
       IRAcosh a -> evalUnaryChecked idx "acosh" (\x -> x >= 1.0) acosh (at a)
       IRAtanh a -> evalUnaryChecked idx "atanh" (\x -> abs x < 1.0) atanh (at a)
       IRSignNonZero a -> evalUnaryChecked idx "sign_nz" (\x -> x /= 0.0) signum (at a)
       IRZeroNonZero a -> evalUnaryChecked idx "zero_nz" (\x -> x /= 0.0) (\_ -> 0.0) (at a)
       IRSech2 a -> evalUnaryChecked idx "sech2" (\_ -> True) sech2Scalar (at a)
       IRInvOnePlusSq a -> evalUnaryChecked idx "inv_one_plus_sq" (\_ -> True) invOnePlusSqScalar (at a)
       IRInvHypot1 a -> evalUnaryChecked idx "inv_hypot1" (\_ -> True) invHypot1Scalar (at a)
       _ -> Left (IRUnsupportedOp idx "unexpected unary op")

evalNodeStruct :: V.Vector IRNode -> Int -> [Int] -> IROp -> [V.Vector Double]
               -> Either IRError (V.Vector Double)
evalNodeStruct ns idx outSh op buf =
  let at r = primPackedAt buf r
      shOf r = irNodeShape (ns V.! r)
      checkFin v =
        let bad = firstNonFinite v
        in if bad >= 0 then Left (IRNonFiniteValue idx bad) else Right v
  in case op of
       IRReshape _ a -> Right (at a)
       IRPermute perm a -> Right (permuteVec (shOf a) perm outSh (at a))
       IRSlice start dims a -> Right (sliceVec (shOf a) start dims (at a))
       IRSliceAdd start baseRef patchRef ->
         checkFin (sliceAddVec (shOf baseRef) start (shOf patchRef) (at baseRef) (at patchRef))
       IRSumAxis axis a -> checkFin (sumAxisVec (shOf a) axis (at a))
       IRExpandAxis axis ext a -> Right (expandAxisVec (shOf a) axis ext (at a))
       IRBroadcastTo dstSh a -> Right (broadcastToVec (shOf a) dstSh (at a))
       IRReduceBroadcast dstSh a -> checkFin (reduceBroadcastVec (shOf a) dstSh (at a))
       IRMatMul a b ->
         case (shOf a, shOf b) of
           ([rM, rK], [_, rN]) -> checkFin (matmulVec rM rK rN (at a) (at b))
           _ -> panic "Numeric.DerivativeIR: validated matmul shape"
       _ -> evalNodeUnary idx op buf

evalOneNode :: V.Vector IRNode -> V.Vector (V.Vector Double) -> V.Vector (V.Vector Double)
            -> Int -> [V.Vector Double] -> Either IRError (V.Vector Double)
evalOneNode ns pVals sVals idx buf =
  let nd = ns V.! idx
      outSh = irNodeShape nd
      outEl = irNodeElems nd
      at r = primPackedAt buf r
      shOf r = irNodeShape (ns V.! r)
      checkFin v =
        let bad = firstNonFinite v
        in if bad >= 0 then Left (IRNonFiniteValue idx bad) else Right v
  in case irNodeOp nd of
       IRPrimalIn k -> Right (pVals V.! k)
       IRSeedIn k -> Right (sVals V.! k)
       IRConst t -> Right (tensorVec t)
       IRZeros _ -> Right (zerosVec outEl)
       IRFill _ x -> Right (fillVec outEl x)
       IRAdd a b -> checkFin (broadcastBinOp (+) (shOf a) (at a) (shOf b) (at b) outSh outEl)
       IRSub a b -> checkFin (broadcastBinOp (-) (shOf a) (at a) (shOf b) (at b) outSh outEl)
       IRMul a b -> checkFin (broadcastBinOp (*) (shOf a) (at a) (shOf b) (at b) outSh outEl)
       IRDiv a b -> broadcastDivChecked idx (shOf a) (at a) (shOf b) (at b) outSh outEl
       op -> evalNodeStruct ns idx outSh op buf

evalProgram :: DerivProgram -> [T.Tensor Double] -> [T.Tensor Double]
            -> Either IRError ([T.Tensor Double], [T.Tensor Double])
evalProgram prog primals seeds =
  case validateBoundArgs "primal" False (dpPrimalInputs prog) primals of
    Left err -> Left err
    Right pVals ->
      case validateBoundArgs "seed" True (dpSeedInputs prog) seeds of
        Left err -> Left err
        Right sVals ->
          let ns = dpNodes prog
              m = V.length ns
              go i buf =
                if i == m then
                  Right (extractOutList ns (dpPrimalOuts prog) buf, extractOutList ns (dpDerivOuts prog) buf)
                else case evalOneNode ns pVals sVals i buf of
                       Left err -> Left err
                       Right v -> go (i + 1) (primListPoke buf i v)
          in if m == 0 then Right ([], [])
             else go 0 (primListAlloc m)

evalJVPProgram :: DerivProgram -> [T.Tensor Double] -> [T.Tensor Double]
               -> Either IRError ([T.Tensor Double], [T.Tensor Double])
evalJVPProgram prog xs vs =
  if dpKind prog /= ProgJVP then Left (IRProgramKindMismatch ProgJVP (dpKind prog))
  else evalProgram prog xs vs

evalVJPProgram :: DerivProgram -> [T.Tensor Double] -> [T.Tensor Double]
               -> Either IRError ([T.Tensor Double], [T.Tensor Double])
evalVJPProgram prog xs ws =
  if dpKind prog /= ProgVJP then Left (IRProgramKindMismatch ProgVJP (dpKind prog))
  else evalProgram prog xs ws

evalGradProgram :: DerivProgram -> [T.Tensor Double]
                -> Either IRError (Double, [T.Tensor Double])
evalGradProgram prog xs =
  if dpKind prog /= ProgGrad then Left (IRProgramKindMismatch ProgGrad (dpKind prog))
  else case evalProgram prog xs [] of
         Left err -> Left err
         Right ([yT], gs) ->
           case T.values yT of
             [y] -> Right (y, gs)
             _ -> Left (IRNonScalarOutput 0 (T.shape yT))
         Right (ys, _) -> Left (IRWrongSeedCount 1 (length ys))

-- =========================================================================
-- Human-Readable Error Formatting
-- =========================================================================

showShape :: [Int] -> Str
showShape ds = B.build (bIntList ds)

showKind :: ProgramKind -> Str
showKind k = B.build (bKind k)

formatIRError :: IRError -> Str
formatIRError err = case err of
  IRInvalidBudget msg -> "invalid derivative budget: " <> msg
  IRPrimalBudgetExceeded lim got ->
    "primal node budget exceeded: limit=" <> showInt lim <> " needed=" <> showInt got
  IRDerivBudgetExceeded lim got ->
    "derivative expansion budget exceeded: limit=" <> showInt lim <> " needed=" <> showInt got
  IRStorageBudgetExceeded ctx lim got ->
    "storage budget exceeded at ref " <> showInt ctx <> ": limit_bytes=" <> showInt lim <> " required_bytes=" <> showInt got
  IRRankExceeded ctx lim got ->
    "rank exceeded at ref " <> showInt ctx <> ": limit=" <> showInt lim <> " actual=" <> showInt got
  IRInvalidShape ctx sh ->
    "invalid shape at ref " <> showInt ctx <> ": " <> showShape sh
  IRSizeOverflow ctx sh ->
    "checked size overflow at ref " <> showInt ctx <> ": " <> showShape sh
  IRInvalidInputRef nd bad n ->
    "invalid primal input reference at %" <> showInt nd <> ": " <> showInt bad <> " out of [0," <> showInt n <> ")"
  IRInvalidSeedRef nd bad n ->
    "invalid seed input reference at %" <> showInt nd <> ": " <> showInt bad <> " out of [0," <> showInt n <> ")"
  IRInvalidNodeRef nd bad n ->
    "invalid node reference at %" <> showInt nd <> ": %" <> showInt bad <> " out of [0," <> showInt n <> ")"
  IRInvalidOutputRef lbl pos bad n ->
    "invalid " <> lbl <> " output reference at index " <> showInt pos <> ": %" <> showInt bad <> " out of [0," <> showInt n <> ")"
  IRUnsupportedOp nd msg ->
    "unsupported operation at %" <> showInt nd <> ": " <> msg
  IRIncompatibleBroadcast nd a b ->
    "incompatible broadcast at %" <> showInt nd <> ": " <> showShape a <> " vs " <> showShape b
  IRInvalidBroadcastTarget nd src dst ->
    "invalid broadcast target at %" <> showInt nd <> ": " <> showShape src <> " -> " <> showShape dst
  IRInvalidReduceTarget nd src dst ->
    "invalid broadcast reduction target at %" <> showInt nd <> ": " <> showShape src <> " -> " <> showShape dst
  IRInvalidReshape nd a b ->
    "invalid reshape at %" <> showInt nd <> ": " <> showShape a <> " -> " <> showShape b
  IRInvalidPermutation nd p r ->
    "invalid permutation at %" <> showInt nd <> ": " <> showShape p <> " for rank " <> showInt r
  IRInvalidSlice nd sh s d ->
    "invalid slice at %" <> showInt nd <> ": shape=" <> showShape sh <> " start=" <> showShape s <> " dims=" <> showShape d
  IRInvalidSliceAdd nd bSh pSh s ->
    "invalid slice_add at %" <> showInt nd <> ": base=" <> showShape bSh <> " patch=" <> showShape pSh <> " start=" <> showShape s
  IRInvalidAxis nd ax r ->
    "invalid axis at %" <> showInt nd <> ": axis=" <> showInt ax <> " for rank " <> showInt r
  IRInvalidExpand nd sh ax ext ->
    "invalid expand_axis at %" <> showInt nd <> ": shape=" <> showShape sh <> " axis=" <> showInt ax <> " extent=" <> showInt ext
  IRInvalidMatMulRank nd a b ->
    "invalid matmul rank at %" <> showInt nd <> ": " <> showShape a <> " @ " <> showShape b
  IRInvalidMatMulInner nd a b ->
    "incompatible matmul inner dimensions at %" <> showInt nd <> ": " <> showShape a <> " @ " <> showShape b
  IRNonScalarOutput pos sh ->
    "non-scalar output at output " <> showInt pos <> ": " <> showShape sh
  IRProgramKindMismatch expK actK ->
    "program kind mismatch: expected=" <> showKind expK <> " actual=" <> showKind actK
  IRWrongInputCount expN actN ->
    "wrong primal input count: expected=" <> showInt expN <> " actual=" <> showInt actN
  IRWrongSeedCount expN actN ->
    "wrong seed input count: expected=" <> showInt expN <> " actual=" <> showInt actN
  IRInputShapeMismatch idx expSh actSh ->
    "primal input shape mismatch at input " <> showInt idx <> ": expected=" <> showShape expSh <> " actual=" <> showShape actSh
  IRSeedShapeMismatch idx expSh actSh ->
    "seed input shape mismatch at seed " <> showInt idx <> ": expected=" <> showShape expSh <> " actual=" <> showShape actSh
  IRNonFiniteConstant nd el ->
    "non-finite constant at %" <> showInt nd <> " element " <> showInt el
  IRNonFiniteInput lbl idx el ->
    "non-finite " <> lbl <> " input at index " <> showInt idx <> " element " <> showInt el
  IRDomainError nd opName el ->
    "domain error at %" <> showInt nd <> " (" <> opName <> ") element " <> showInt el
  IRNonFiniteValue nd el ->
    "non-finite value at %" <> showInt nd <> " element " <> showInt el
  IRTraceFailed msg ->
    "trace failed: " <> msg
