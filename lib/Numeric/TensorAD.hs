-- Checked binary64 tensor automatic differentiation over an opaque, immutable,
-- topologically ordered DAG. Follows Data.Tensor for row-major layout,
-- rank-zero scalars, zero extents, and trailing-axis broadcasting.
-- Supports primal evaluation, scalar-loss reverse gradients, forward-mode JVP,
-- and reverse-mode VJP without materializing dense Jacobians.
module Numeric.TensorAD
  ( Graph
  , TensorOp(..)
  , GraphBudget(..)
  , defaultGraphBudget
  , TensorADError(..)
  , ExecutionPlan(..)
  , SweepStats(..)
  , GraphBuilder
  , scalarTensor
  , zerosTensor
  , tensorFromList
  , tensorDot
  , tensorListDot
  , compileGraph
  , compileScalarGraph
  , emptyBuilder
  , declareInput
  , addInput
  , addConst
  , addAdd
  , addSub
  , addMul
  , addNeg
  , addReshape
  , addPermute
  , addSlice
  , addSumAxis
  , addSumAll
  , addMatMul
  , finishGraph
  , finishScalarGraph
  , graphNodeCount
  , graphInputCount
  , graphOutputCount
  , graphInputShapes
  , graphOutputShapes
  , graphNodeShapes
  , graphNodeOps
  , graphOutputs
  , graphBudget
  , evalPlan
  , jvpPlan
  , vjpPlan
  , evalGraph
  , valueGradient
  , jvp
  , vjp
  , jvpWithStats
  , vjpWithStats
  , formatError
  ) where

import FastPrelude
import qualified Data.Matrix as M
import qualified Data.Tensor as T
import qualified Data.Vector as V
import Numeric.Stable (finite)

-- =========================================================================
-- Public Types
-- =========================================================================

data TensorOp
  = OpInput Int
  | OpConst (T.Tensor Double)
  | OpAdd Int Int
  | OpSub Int Int
  | OpMul Int Int
  | OpNeg Int
  | OpReshape [Int] Int
  | OpPermute [Int] Int
  | OpSlice [Int] [Int] Int
  | OpSumAxis Int Int
  | OpMatMul Int Int

sameTensorBits :: T.Tensor Double -> T.Tensor Double -> Bool
sameTensorBits a b =
  if T.shape a /= T.shape b then False
  else let va = tensorVec a
           vb = tensorVec b
           n = V.length va
           go i = if i == n then True
                  else if f64ToBits (va V.! i) == f64ToBits (vb V.! i) then go (i + 1)
                  else False
       in V.length vb == n && go 0

instance Eq TensorOp where
  OpInput a == OpInput b = a == b
  OpConst a == OpConst b = sameTensorBits a b
  OpAdd a b == OpAdd c d = a == c && b == d
  OpSub a b == OpSub c d = a == c && b == d
  OpMul a b == OpMul c d = a == c && b == d
  OpNeg a == OpNeg b = a == b
  OpReshape s1 a == OpReshape s2 b = s1 == s2 && a == b
  OpPermute p1 a == OpPermute p2 b = p1 == p2 && a == b
  OpSlice s1 d1 a == OpSlice s2 d2 b = s1 == s2 && d1 == d2 && a == b
  OpSumAxis x1 a == OpSumAxis x2 b = x1 == x2 && a == b
  OpMatMul a b == OpMatMul c d = a == c && b == d
  _ == _ = False

-- Graph construction (node count, rank) is bounded independently of tensor
-- storage (per-tensor bytes and aggregate sweep bytes).
data GraphBudget = GraphBudget
  { maxGraphNodes  :: Int
  , maxTensorBytes :: Int
  , maxTotalBytes  :: Int
  , maxRank        :: Int
  } deriving (Eq, Show)

defaultGraphBudget :: GraphBudget
defaultGraphBudget = GraphBudget
  { maxGraphNodes  = 65536
  , maxTensorBytes = 67108864
  , maxTotalBytes  = 268435456
  , maxRank        = 32
  }

data TensorADError
  = InvalidBudget Str
  | NodeBudgetExceeded Int Int
  | StorageBudgetExceeded Int Int Int
  | RankExceeded Int Int Int
  | InvalidShape Int [Int]
  | SizeOverflow Int [Int]
  | InvalidInputRef Int Int Int
  | InvalidNodeRef Int Int Int
  | InvalidOutputRef Int Int Int
  | IncompatibleBroadcast Int [Int] [Int]
  | InvalidReshape Int [Int] [Int]
  | InvalidPermutation Int [Int] Int
  | InvalidSlice Int [Int] [Int] [Int]
  | InvalidAxis Int Int Int
  | InvalidMatMulRank Int [Int] [Int]
  | InvalidMatMulInner Int [Int] [Int]
  | NonScalarOutput Int [Int]
  | WrongInputCount Int Int
  | WrongSeedCount Str Int Int
  | InputShapeMismatch Int [Int] [Int]
  | SeedShapeMismatch Str Int [Int] [Int]
  | NonFiniteConstant Int Int
  | NonFiniteInput Str Int Int
  | NonFiniteValue Int Int
  | NonFiniteDerivative Str Int Int
  deriving (Eq, Show)

data ExecutionPlan = ExecutionPlan
  { planNodeCount         :: Int
  , planInputCount        :: Int
  , planOutputCount       :: Int
  , planInputElements     :: Int
  , planOutputElements    :: Int
  , planTotalNodeElements :: Int
  , planMaxNodeBytes      :: Int
  , planPrimalSweeps      :: Int
  , planForwardSweeps     :: Int
  , planReverseSweeps     :: Int
  , planScratchBytes      :: Int
  } deriving (Eq, Show)

data SweepStats = SweepStats
  { statForwardSweeps  :: Int
  , statReverseSweeps  :: Int
  , statPrimalNodes    :: Int
  , statDerivNodes     :: Int
  , statAllocatedBytes :: Int
  } deriving (Eq, Show)

data CompiledNode = CompiledNode
  { cnOp    :: TensorOp
  , cnShape :: [Int]
  , cnElems :: Int
  , cnBytes :: Int
  }

-- Opaque immutable compiled tensor AD graph.
data Graph = Graph
  { gBudget       :: GraphBudget
  , gInputShapes  :: V.Vector [Int]
  , gInputElems   :: V.Vector Int
  , gInputBytes   :: Int
  , gNodes        :: V.Vector CompiledNode
  , gOutputs      :: V.Vector Int
  , gTotalElems   :: Int
  , gTotalBytes   :: Int
  , gMaxNodeBytes :: Int
  }

data GraphBuilder = GraphBuilder
  { gbBudget   :: GraphBudget
  , gbInputs   :: [[Int]]
  , gbOps      :: [TensorOp]
  , gbShapes   :: [[Int]]
  , gbElems    :: [Int]
  , gbCount    :: Int
  , gbInCount  :: Int
  , gbTotBytes :: Int
  }

-- =========================================================================
-- Tensor Helpers
-- =========================================================================

scalarTensor :: Double -> T.Tensor Double
scalarTensor x =
  case T.fromList [] [x] of
    Just t -> t
    Nothing -> panic "Numeric.TensorAD.scalarTensor: internal error"

zerosTensor :: [Int] -> Either TensorADError (T.Tensor Double)
zerosTensor ds =
  case checkedShapeBytes (-1) (maxRank defaultGraphBudget) (maxTensorBytes defaultGraphBudget) ds of
    Left err -> Left err
    Right (n, _) ->
      case T.fromList ds (V.toList (zerosVec n)) of
        Just t -> Right t
        Nothing -> Left (InvalidShape (-1) ds)

tensorFromList :: [Int] -> [Double] -> Either TensorADError (T.Tensor Double)
tensorFromList ds xs =
  case checkedShapeBytes (-1) (maxRank defaultGraphBudget) (maxTensorBytes defaultGraphBudget) ds of
    Left err -> Left err
    Right (n, _) ->
      let m = length xs
      in if m /= n then Left (InvalidShape (-1) ds)
         else case T.fromList ds (V.toList (V.fromList xs)) of
                Just t -> Right t
                Nothing -> Left (InvalidShape (-1) ds)

tensorDot :: T.Tensor Double -> T.Tensor Double -> Either TensorADError Double
tensorDot a b =
  if T.shape a /= T.shape b then Left (InputShapeMismatch 0 (T.shape a) (T.shape b))
  else let va = tensorVec a
           vb = tensorVec b
           n = V.length va
           go i acc = if i == n then Right acc else go (i + 1) (acc + (va V.! i) * (vb V.! i))
       in go 0 0.0

tensorListDot :: [T.Tensor Double] -> [T.Tensor Double] -> Either TensorADError Double
tensorListDot xs ys =
  let nx = length xs
      ny = length ys
      go idx as bs acc =
        case as of
          [] -> case bs of
            [] -> Right acc
            _ -> Left (WrongInputCount nx ny)
          (a:as1) -> case bs of
            [] -> Left (WrongInputCount nx ny)
            (b:bs1) ->
              if T.shape a /= T.shape b then Left (InputShapeMismatch idx (T.shape a) (T.shape b))
              else case tensorDot a b of
                     Left err -> Left err
                     Right d -> go (idx + 1) as1 bs1 (acc + d)
  in if nx /= ny then Left (WrongInputCount nx ny) else go 0 xs ys 0.0

-- =========================================================================
-- Low-Level Checked Shape, Budget, and Vector Utilities
-- =========================================================================

maxF64Elements :: Int
maxF64Elements = quot maxBound 8

validateBudget :: GraphBudget -> Either TensorADError ()
validateBudget b =
  if maxGraphNodes b < 0 then Left (InvalidBudget "maxGraphNodes must be nonnegative")
  else if maxTensorBytes b < 0 then Left (InvalidBudget "maxTensorBytes must be nonnegative")
  else if maxTotalBytes b < 0 then Left (InvalidBudget "maxTotalBytes must be nonnegative")
  else if maxRank b < 0 then Left (InvalidBudget "maxRank must be nonnegative")
  else Right ()

checkedShapeBytes :: Int -> Int -> Int -> [Int] -> Either TensorADError (Int, Int)
checkedShapeBytes ctxIdx rankLim byteLim ds =
  let r = length ds
      go n [] =
        if n > maxF64Elements then Left (SizeOverflow ctxIdx ds)
        else let bytes = n * 8
             in if bytes > byteLim then Left (StorageBudgetExceeded ctxIdx byteLim bytes)
                else Right (n, bytes)
      go n (d:rest) =
        if d < 0 then Left (InvalidShape ctxIdx ds)
        else if d > 0 && n > quot maxBound d then Left (SizeOverflow ctxIdx ds)
        else go (n * d) rest
  in if r > rankLim then Left (RankExceeded ctxIdx rankLim r)
     else go 1 ds

addCheckedBytes :: Int -> Int -> Int -> Int -> Either TensorADError Int
addCheckedBytes ctxIdx lim acc b =
  if acc > maxBound - b then Left (SizeOverflow ctxIdx [acc, b])
  else let next = acc + b
       in if next > lim then Left (StorageBudgetExceeded ctxIdx lim next)
          else Right next

satAdd :: Int -> Int -> Int
satAdd a b = if a > maxBound - b then maxBound else a + b

tensorVec :: T.Tensor Double -> V.Vector Double
tensorVec t = V.fromList (T.values t)

wrapTensor :: [Int] -> V.Vector Double -> T.Tensor Double
wrapTensor ds v =
  case T.fromList ds (V.toList v) of
    Just t -> t
    Nothing -> panic "Numeric.TensorAD: internal shape mismatch"

packIntList :: [Int] -> [Int]
packIntList xs = V.toList (V.fromList xs)

zerosBuf :: Int -> [Double]
zerosBuf n =
  let go i buf = if i == n then buf else go (i + 1) (primListPoke buf i 0.0)
  in if n == 0 then [] else go 0 (primListAlloc n)

zerosVec :: Int -> V.Vector Double
zerosVec n = V.fromList (zerosBuf n)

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
  let go [] _ acc = acc
      go (d:rest) st acc = go rest (st * d) (st : acc)
  in go (reverse ds) 1 []

mappedBroadcastStrides :: [Int] -> [Int] -> [Int]
mappedBroadcastStrides dst src =
  let rDst = length dst
      rSrc = length src
      stSrc = rowStrides src
      pad = replicate (rDst - rSrc) 0
      mapped = zipWith (\d s -> if d == 1 then 0 else s) src stSrc
  in pad ++ mapped

-- =========================================================================
-- Shape Inference & Validation (Shared Across Compilation & Execution)
-- =========================================================================

broadcastShape :: Int -> [Int] -> [Int] -> Either TensorADError [Int]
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
            _ -> Left (IncompatibleBroadcast idx a b)
          (x:xs1) -> case ys of
            [] -> Left (IncompatibleBroadcast idx a b)
            (y:ys1) ->
              if x == 1 then go xs1 ys1 (y : acc)
              else if y == 1 || x == y then go xs1 ys1 (x : acc)
              else Left (IncompatibleBroadcast idx a b)
  in go ea eb []

validatePermutation :: Int -> [Int] -> [Int] -> Either TensorADError [Int]
validatePermutation idx sh perm =
  let r = length sh
      shP = packIntList sh
      initSeen i buf = if i == r then buf else initSeen (i + 1) (primListPoke buf i 0)
      check [] _ acc = Right (reverse acc)
      check (p:ps) seen acc =
        if p < 0 || p >= r then Left (InvalidPermutation idx perm r)
        else if primPackedAt seen p /= 0 then Left (InvalidPermutation idx perm r)
        else check ps (primListPoke seen p 1) (primPackedAt shP p : acc)
  in if length perm /= r then Left (InvalidPermutation idx perm r)
     else if r == 0 then Right []
     else check perm (initSeen 0 (primListAlloc r)) []

invPerm :: [Int] -> [Int]
invPerm perm =
  let r = length perm
      go _ [] buf = buf
      go k (p:ps) buf = go (k + 1) ps (primListPoke buf p k)
  in if r == 0 then [] else go 0 perm (primListAlloc r)

validateSlice :: Int -> [Int] -> [Int] -> [Int] -> Either TensorADError [Int]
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
              (n:ns1) ->
                if s >= 0 && d >= 0 && d <= n && s <= n - d
                then ok ss1 ds1 ns1
                else False
  in if length start /= r || length dims /= r || not (ok start dims sh)
     then Left (InvalidSlice idx sh start dims)
     else Right dims

validateSumAxis :: Int -> [Int] -> Int -> Either TensorADError [Int]
validateSumAxis idx sh axis =
  let r = length sh
  in if axis < 0 || axis >= r then Left (InvalidAxis idx axis r)
     else Right (take axis sh ++ drop (axis + 1) sh)

validateMatMul :: Int -> [Int] -> [Int] -> Either TensorADError [Int]
validateMatMul idx shA shB =
  case (shA, shB) of
    ([m, k1], [k2, n]) ->
      if k1 /= k2 then Left (InvalidMatMulInner idx shA shB)
      else Right [m, n]
    _ -> Left (InvalidMatMulRank idx shA shB)

-- =========================================================================
-- Graph Compilation
-- =========================================================================

compileGraph :: GraphBudget -> [[Int]] -> [TensorOp] -> [Int] -> Either TensorADError Graph
compileGraph budget inputShapes ops outputs =
  case validateBudget budget of
    Left err -> Left err
    Right () ->
      let checkInputs _ [] accShapes accElems accBytes =
            Right (V.fromList (reverse accShapes), V.fromList (reverse accElems), accBytes)
          checkInputs k (sh:rest) accShapes accElems accBytes =
            case checkedShapeBytes (-1 - k) (maxRank budget) (maxTensorBytes budget) sh of
              Left err -> Left err
              Right (el, by) ->
                case addCheckedBytes (-1 - k) (maxTotalBytes budget) accBytes by of
                  Left err -> Left err
                  Right nextBytes -> checkInputs (k + 1) rest (sh : accShapes) (el : accElems) nextBytes
      in case checkInputs 0 inputShapes [] [] 0 of
           Left err -> Left err
           Right (inShapesV, inElemsV, inBytes) ->
             let nOps = length ops
                 nIns = V.length inShapesV
             in if nOps > maxGraphNodes budget then Left (NodeBudgetExceeded (maxGraphNodes budget) nOps)
                else
                  let nodeBuf0 = if nOps == 0 then [] else primListAlloc nOps
                      refNode i buf r =
                        if r < 0 || r >= i then Left (InvalidNodeRef i r i)
                        else Right (primPackedAt buf r)
                      step i [] buf totElems totBytes maxB =
                        let nodesV = V.fromList buf
                            checkOuts _ [] = Right ()
                            checkOuts pos (r:rs) =
                              if r < 0 || r >= nOps then Left (InvalidOutputRef pos r nOps)
                              else checkOuts (pos + 1) rs
                        in case checkOuts 0 outputs of
                             Left err -> Left err
                             Right () ->
                               Right (Graph budget inShapesV inElemsV inBytes nodesV (V.fromList outputs) totElems totBytes maxB)
                      step i (op:rest) buf totElems totBytes maxB =
                        let inferred = case op of
                              OpInput k ->
                                if k < 0 || k >= nIns then Left (InvalidInputRef i k nIns)
                                else Right (inShapesV V.! k)
                              OpConst t ->
                                let v = tensorVec t
                                    bad = firstNonFinite v
                                in if bad >= 0 then Left (NonFiniteConstant i bad)
                                   else Right (T.shape t)
                              OpAdd a b ->
                                case refNode i buf a of
                                  Left e -> Left e
                                  Right na -> case refNode i buf b of
                                    Left e -> Left e
                                    Right nb -> broadcastShape i (cnShape na) (cnShape nb)
                              OpSub a b ->
                                case refNode i buf a of
                                  Left e -> Left e
                                  Right na -> case refNode i buf b of
                                    Left e -> Left e
                                    Right nb -> broadcastShape i (cnShape na) (cnShape nb)
                              OpMul a b ->
                                case refNode i buf a of
                                  Left e -> Left e
                                  Right na -> case refNode i buf b of
                                    Left e -> Left e
                                    Right nb -> broadcastShape i (cnShape na) (cnShape nb)
                              OpNeg a ->
                                case refNode i buf a of
                                  Left e -> Left e
                                  Right na -> Right (cnShape na)
                              OpReshape ds a ->
                                case refNode i buf a of
                                  Left e -> Left e
                                  Right na ->
                                    case checkedShapeBytes i (maxRank budget) (maxTensorBytes budget) ds of
                                      Left e -> Left e
                                      Right (newEl, _) ->
                                        if newEl /= cnElems na then Left (InvalidReshape i (cnShape na) ds)
                                        else Right ds
                              OpPermute perm a ->
                                case refNode i buf a of
                                  Left e -> Left e
                                  Right na -> validatePermutation i (cnShape na) perm
                              OpSlice start dims a ->
                                case refNode i buf a of
                                  Left e -> Left e
                                  Right na -> validateSlice i (cnShape na) start dims
                              OpSumAxis axis a ->
                                case refNode i buf a of
                                  Left e -> Left e
                                  Right na -> validateSumAxis i (cnShape na) axis
                              OpMatMul a b ->
                                case refNode i buf a of
                                  Left e -> Left e
                                  Right na -> case refNode i buf b of
                                    Left e -> Left e
                                    Right nb -> validateMatMul i (cnShape na) (cnShape nb)
                        in case inferred of
                             Left err -> Left err
                             Right outSh ->
                               case checkedShapeBytes i (maxRank budget) (maxTensorBytes budget) outSh of
                                 Left err -> Left err
                                 Right (el, by) ->
                                   case addCheckedBytes i (maxTotalBytes budget) totBytes by of
                                     Left err -> Left err
                                     Right nextTotBytes ->
                                       let cn = CompiledNode op outSh el by
                                           nextMax = if by > maxB then by else maxB
                                       in step (i + 1) rest (primListPoke buf i cn) (totElems + el) nextTotBytes nextMax
                  in step 0 ops nodeBuf0 0 0 0

compileScalarGraph :: GraphBudget -> [[Int]] -> [TensorOp] -> Int -> Either TensorADError Graph
compileScalarGraph budget inputShapes ops outRef =
  case compileGraph budget inputShapes ops [outRef] of
    Left err -> Left err
    Right g ->
      let outSh = cnShape (gNodes g V.! outRef)
      in if null outSh then Right g
         else Left (NonScalarOutput 0 outSh)

-- =========================================================================
-- Ergonomic Pure Graph Builder
-- =========================================================================

emptyBuilder :: GraphBudget -> GraphBuilder
emptyBuilder b = GraphBuilder b [] [] [] [] 0 0 0

declareInput :: [Int] -> GraphBuilder -> Either TensorADError (Int, GraphBuilder)
declareInput sh gb =
  case validateBudget (gbBudget gb) of
    Left err -> Left err
    Right () ->
      let b = gbBudget gb
          k = gbInCount gb
      in case checkedShapeBytes (-1 - k) (maxRank b) (maxTensorBytes b) sh of
           Left err -> Left err
           Right _ ->
             Right (k, gb { gbInputs = sh : gbInputs gb, gbInCount = k + 1 })

builderNodeShape :: Int -> GraphBuilder -> Either TensorADError ([Int], Int)
builderNodeShape ref gb =
  let n = gbCount gb
  in if ref < 0 || ref >= n then Left (InvalidNodeRef n ref n)
     else let off = n - 1 - ref
          in Right (gbShapes gb !! off, gbElems gb !! off)

pushOp :: TensorOp -> [Int] -> GraphBuilder -> Either TensorADError (Int, GraphBuilder)
pushOp op sh gb =
  let b = gbBudget gb
      idx = gbCount gb
  in case validateBudget b of
       Left err -> Left err
       Right () ->
         if idx + 1 > maxGraphNodes b then Left (NodeBudgetExceeded (maxGraphNodes b) (idx + 1))
         else case checkedShapeBytes idx (maxRank b) (maxTensorBytes b) sh of
                Left err -> Left err
                Right (el, by) ->
                  case addCheckedBytes idx (maxTotalBytes b) (gbTotBytes gb) by of
                    Left err -> Left err
                    Right nextBytes ->
                      Right (idx, gb { gbOps = op : gbOps gb
                                     , gbShapes = sh : gbShapes gb
                                     , gbElems = el : gbElems gb
                                     , gbCount = idx + 1
                                     , gbTotBytes = nextBytes })

addInput :: [Int] -> GraphBuilder -> Either TensorADError (Int, GraphBuilder)
addInput sh gb =
  case declareInput sh gb of
    Left err -> Left err
    Right (k, gb1) -> pushOp (OpInput k) sh gb1

addConst :: T.Tensor Double -> GraphBuilder -> Either TensorADError (Int, GraphBuilder)
addConst t gb =
  let idx = gbCount gb
      bad = firstNonFinite (tensorVec t)
  in if bad >= 0 then Left (NonFiniteConstant idx bad)
     else pushOp (OpConst t) (T.shape t) gb

addAdd :: Int -> Int -> GraphBuilder -> Either TensorADError (Int, GraphBuilder)
addAdd a b gb =
  case builderNodeShape a gb of
    Left e -> Left e
    Right (shA, _) -> case builderNodeShape b gb of
      Left e -> Left e
      Right (shB, _) -> case broadcastShape (gbCount gb) shA shB of
        Left e -> Left e
        Right shOut -> pushOp (OpAdd a b) shOut gb

addSub :: Int -> Int -> GraphBuilder -> Either TensorADError (Int, GraphBuilder)
addSub a b gb =
  case builderNodeShape a gb of
    Left e -> Left e
    Right (shA, _) -> case builderNodeShape b gb of
      Left e -> Left e
      Right (shB, _) -> case broadcastShape (gbCount gb) shA shB of
        Left e -> Left e
        Right shOut -> pushOp (OpSub a b) shOut gb

addMul :: Int -> Int -> GraphBuilder -> Either TensorADError (Int, GraphBuilder)
addMul a b gb =
  case builderNodeShape a gb of
    Left e -> Left e
    Right (shA, _) -> case builderNodeShape b gb of
      Left e -> Left e
      Right (shB, _) -> case broadcastShape (gbCount gb) shA shB of
        Left e -> Left e
        Right shOut -> pushOp (OpMul a b) shOut gb

addNeg :: Int -> GraphBuilder -> Either TensorADError (Int, GraphBuilder)
addNeg a gb =
  case builderNodeShape a gb of
    Left e -> Left e
    Right (shA, _) -> pushOp (OpNeg a) shA gb

addReshape :: [Int] -> Int -> GraphBuilder -> Either TensorADError (Int, GraphBuilder)
addReshape ds a gb =
  let b = gbBudget gb
      idx = gbCount gb
  in case builderNodeShape a gb of
       Left e -> Left e
       Right (shA, elA) ->
         case checkedShapeBytes idx (maxRank b) (maxTensorBytes b) ds of
           Left e -> Left e
           Right (elNew, _) ->
             if elNew /= elA then Left (InvalidReshape idx shA ds)
             else pushOp (OpReshape ds a) ds gb

addPermute :: [Int] -> Int -> GraphBuilder -> Either TensorADError (Int, GraphBuilder)
addPermute perm a gb =
  case builderNodeShape a gb of
    Left e -> Left e
    Right (shA, _) -> case validatePermutation (gbCount gb) shA perm of
      Left e -> Left e
      Right shOut -> pushOp (OpPermute perm a) shOut gb

addSlice :: [Int] -> [Int] -> Int -> GraphBuilder -> Either TensorADError (Int, GraphBuilder)
addSlice start dims a gb =
  case builderNodeShape a gb of
    Left e -> Left e
    Right (shA, _) -> case validateSlice (gbCount gb) shA start dims of
      Left e -> Left e
      Right shOut -> pushOp (OpSlice start dims a) shOut gb

addSumAxis :: Int -> Int -> GraphBuilder -> Either TensorADError (Int, GraphBuilder)
addSumAxis axis a gb =
  case builderNodeShape a gb of
    Left e -> Left e
    Right (shA, _) -> case validateSumAxis (gbCount gb) shA axis of
      Left e -> Left e
      Right shOut -> pushOp (OpSumAxis axis a) shOut gb

addSumAll :: Int -> GraphBuilder -> Either TensorADError (Int, GraphBuilder)
addSumAll a gb =
  case builderNodeShape a gb of
    Left e -> Left e
    Right (shA, _) ->
      let go r cur bCur =
            if r <= 0 then Right (cur, bCur)
            else case addSumAxis (r - 1) cur bCur of
                   Left err -> Left err
                   Right (nextRef, bNext) -> go (r - 1) nextRef bNext
      in go (length shA) a gb

addMatMul :: Int -> Int -> GraphBuilder -> Either TensorADError (Int, GraphBuilder)
addMatMul a b gb =
  case builderNodeShape a gb of
    Left e -> Left e
    Right (shA, _) -> case builderNodeShape b gb of
      Left e -> Left e
      Right (shB, _) -> case validateMatMul (gbCount gb) shA shB of
        Left e -> Left e
        Right shOut -> pushOp (OpMatMul a b) shOut gb

finishGraph :: [Int] -> GraphBuilder -> Either TensorADError Graph
finishGraph outs gb =
  compileGraph (gbBudget gb) (reverse (gbInputs gb)) (reverse (gbOps gb)) outs

finishScalarGraph :: Int -> GraphBuilder -> Either TensorADError Graph
finishScalarGraph outRef gb =
  compileScalarGraph (gbBudget gb) (reverse (gbInputs gb)) (reverse (gbOps gb)) outRef

-- =========================================================================
-- Graph Inspection & Execution Plans
-- =========================================================================

graphNodeCount :: Graph -> Int
graphNodeCount g = V.length (gNodes g)

graphInputCount :: Graph -> Int
graphInputCount g = V.length (gInputShapes g)

graphOutputCount :: Graph -> Int
graphOutputCount g = V.length (gOutputs g)

graphInputShapes :: Graph -> [[Int]]
graphInputShapes g = V.toList (gInputShapes g)

graphOutputShapes :: Graph -> [[Int]]
graphOutputShapes g =
  let outs = gOutputs g
      ns = gNodes g
      m = V.length outs
      go i acc = if i < 0 then acc else go (i - 1) (cnShape (ns V.! (outs V.! i)) : acc)
  in go (m - 1) []

graphNodeShapes :: Graph -> [[Int]]
graphNodeShapes g =
  let ns = gNodes g
      m = V.length ns
      go i acc = if i < 0 then acc else go (i - 1) (cnShape (ns V.! i) : acc)
  in go (m - 1) []

graphNodeOps :: Graph -> [TensorOp]
graphNodeOps g =
  let ns = gNodes g
      m = V.length ns
      go i acc = if i < 0 then acc else go (i - 1) (cnOp (ns V.! i) : acc)
  in go (m - 1) []

graphOutputs :: Graph -> [Int]
graphOutputs g = V.toList (gOutputs g)

graphBudget :: Graph -> GraphBudget
graphBudget = gBudget

sumInputElems :: Graph -> Int
sumInputElems g = V.foldl (+) 0 (gInputElems g)

sumOutputElems :: Graph -> Int
sumOutputElems g =
  let outs = gOutputs g
      ns = gNodes g
      m = V.length outs
      go i acc = if i == m then acc else go (i + 1) (acc + cnElems (ns V.! (outs V.! i)))
  in go 0 0

mkPlan :: Graph -> Int -> Int -> Int -> Int -> ExecutionPlan
mkPlan g pSw fSw rSw scratch = ExecutionPlan
  { planNodeCount         = graphNodeCount g
  , planInputCount        = graphInputCount g
  , planOutputCount       = graphOutputCount g
  , planInputElements     = sumInputElems g
  , planOutputElements    = sumOutputElems g
  , planTotalNodeElements = gTotalElems g
  , planMaxNodeBytes      = gMaxNodeBytes g
  , planPrimalSweeps      = pSw
  , planForwardSweeps     = fSw
  , planReverseSweeps     = rSw
  , planScratchBytes      = scratch
  }

evalPlan :: Graph -> ExecutionPlan
evalPlan g = mkPlan g 1 0 0 (gTotalBytes g)

jvpPlan :: Graph -> ExecutionPlan
jvpPlan g = mkPlan g 1 1 0 (satAdd (gTotalBytes g) (gTotalBytes g))

vjpPlan :: Graph -> ExecutionPlan
vjpPlan g = mkPlan g 1 0 1 (satAdd (satAdd (gTotalBytes g) (gTotalBytes g)) (gInputBytes g))

-- =========================================================================
-- Core Numerical Tensor Kernels (Pure, Tail-Recursive, Packed)
-- =========================================================================

addVecs :: V.Vector Double -> V.Vector Double -> V.Vector Double
addVecs a b =
  let n = V.length a
  in if n == 0 then a
     else V.generate n (\i -> (a V.! i) + (b V.! i))

negVec :: V.Vector Double -> V.Vector Double
negVec a =
  let n = V.length a
  in if n == 0 then a
     else V.generate n (\i -> negate (a V.! i))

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

sliceAccumBuf :: [Int] -> [Int] -> [Int] -> [Double] -> V.Vector Double -> V.Vector Double
sliceAccumBuf dstSh start patchSh buf0 patchV =
  let patchElems = V.length patchV
  in if patchElems == 0 then V.fromList buf0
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
       in go 0 buf0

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

-- Reuse Data.Matrix.multiply for deterministic ordered binary64 GEMM,
-- folding transpose indexing into the matrix construction to avoid extra copies.
matmulVec :: Int -> Int -> Int -> Bool -> Bool -> V.Vector Double -> V.Vector Double -> V.Vector Double
matmulVec m k n transA transB va vb =
  if m == 0 || n == 0 then V.fromList []
  else if k == 0 then zerosVec (m * n)
  else
    let ma = if transA
             then M.generate m k (\i p -> va V.! (p * m + i))
             else M.generate m k (\i p -> va V.! (i * k + p))
        mb = if transB
             then M.generate k n (\p j -> vb V.! (j * k + p))
             else M.generate k n (\p j -> vb V.! (p * n + j))
        mc = M.multiply ma mb
    in V.generate (m * n) (\idx -> M.at mc (quot idx n) (rem idx n))

-- =========================================================================
-- Input & Seed Validation (Rejected Before Any Kernel Runs)
-- =========================================================================

validateArgList :: Str -> Bool -> V.Vector [Int] -> [T.Tensor Double]
                -> Either TensorADError (V.Vector (V.Vector Double))
validateArgList label isSeed expectedShapes args =
  let expected = V.length expectedShapes
      actual = length args
      go i [] buf = Right (V.fromList buf)
      go i (t:ts) buf =
        let expSh = expectedShapes V.! i
            actSh = T.shape t
        in if actSh /= expSh then
             Left (if isSeed then SeedShapeMismatch label i expSh actSh
                   else InputShapeMismatch i expSh actSh)
           else
             let v = tensorVec t
                 bad = firstNonFinite v
             in if bad >= 0 then Left (NonFiniteInput label i bad)
                else go (i + 1) ts (primListPoke buf i v)
  in if actual /= expected then
       Left (if isSeed then WrongSeedCount label expected actual
             else WrongInputCount expected actual)
     else if expected == 0 then Right (V.fromList [])
     else go 0 args (primListAlloc expected)

-- =========================================================================
-- Direct Evaluators: Primal, JVP, VJP, ValueGradient
-- =========================================================================

evalNodePrimal :: V.Vector CompiledNode -> V.Vector (V.Vector Double) -> [V.Vector Double]
               -> Int -> V.Vector Double
evalNodePrimal nodes inVals pBuf idx =
  let cn = nodes V.! idx
      atP r = primPackedAt pBuf r
      shOf r = cnShape (nodes V.! r)
  in case cnOp cn of
       OpInput k -> inVals V.! k
       OpConst t -> tensorVec t
       OpAdd a b -> broadcastBinOp (+) (shOf a) (atP a) (shOf b) (atP b) (cnShape cn) (cnElems cn)
       OpSub a b -> broadcastBinOp (-) (shOf a) (atP a) (shOf b) (atP b) (cnShape cn) (cnElems cn)
       OpMul a b -> broadcastBinOp (*) (shOf a) (atP a) (shOf b) (atP b) (cnShape cn) (cnElems cn)
       OpNeg a -> negVec (atP a)
       OpReshape _ a -> atP a
       OpPermute perm a -> permuteVec (shOf a) perm (cnShape cn) (atP a)
       OpSlice start dims a -> sliceVec (shOf a) start dims (atP a)
       OpSumAxis axis a -> sumAxisVec (shOf a) axis (atP a)
       OpMatMul a b ->
         case (shOf a, shOf b) of
           ([m, k], [_, n]) -> matmulVec m k n False False (atP a) (atP b)
           _ -> panic "Numeric.TensorAD: validated matmul shape"

extractOutputs :: Graph -> [V.Vector Double] -> [T.Tensor Double]
extractOutputs g buf =
  let outs = gOutputs g
      ns = gNodes g
      m = V.length outs
      go i acc =
        if i < 0 then acc
        else let r = outs V.! i
                 sh = cnShape (ns V.! r)
             in go (i - 1) (wrapTensor sh (primPackedAt buf r) : acc)
  in go (m - 1) []

evalGraph :: Graph -> [T.Tensor Double] -> Either TensorADError [T.Tensor Double]
evalGraph g xs =
  case validateArgList "primal" False (gInputShapes g) xs of
    Left err -> Left err
    Right inVals ->
      let ns = gNodes g
          m = V.length ns
          go i pBuf =
            if i == m then Right (extractOutputs g pBuf)
            else let v = evalNodePrimal ns inVals pBuf i
                     bad = firstNonFinite v
                 in if bad >= 0 then Left (NonFiniteValue i bad)
                    else go (i + 1) (primListPoke pBuf i v)
      in if m == 0 then Right []
         else go 0 (primListAlloc m)

-- Single forward sweep computing (F(x), J(x) v).
jvpWithStats :: Graph -> [T.Tensor Double] -> [T.Tensor Double]
             -> Either TensorADError ([T.Tensor Double], [T.Tensor Double], SweepStats)
jvpWithStats g xs vs =
  case validateArgList "primal" False (gInputShapes g) xs of
    Left err -> Left err
    Right inVals ->
      case validateArgList "tangent" True (gInputShapes g) vs of
        Left err -> Left err
        Right tanVals ->
          let ns = gNodes g
              m = V.length ns
              evalTan i pBuf tBuf =
                let cn = ns V.! i
                    atP r = primPackedAt pBuf r
                    atT r = primPackedAt tBuf r
                    shOf r = cnShape (ns V.! r)
                    outSh = cnShape cn
                    outEl = cnElems cn
                in case cnOp cn of
                     OpInput k -> tanVals V.! k
                     OpConst _ -> zerosVec outEl
                     OpAdd a b -> broadcastBinOp (+) (shOf a) (atT a) (shOf b) (atT b) outSh outEl
                     OpSub a b -> broadcastBinOp (-) (shOf a) (atT a) (shOf b) (atT b) outSh outEl
                     OpMul a b ->
                       let t1 = broadcastBinOp (*) (shOf a) (atT a) (shOf b) (atP b) outSh outEl
                           t2 = broadcastBinOp (*) (shOf a) (atP a) (shOf b) (atT b) outSh outEl
                       in addVecs t1 t2
                     OpNeg a -> negVec (atT a)
                     OpReshape _ a -> atT a
                     OpPermute perm a -> permuteVec (shOf a) perm outSh (atT a)
                     OpSlice start dims a -> sliceVec (shOf a) start dims (atT a)
                     OpSumAxis axis a -> sumAxisVec (shOf a) axis (atT a)
                     OpMatMul a b ->
                       case (shOf a, shOf b) of
                         ([rM, rK], [_, rN]) ->
                           let t1 = matmulVec rM rK rN False False (atT a) (atP b)
                               t2 = matmulVec rM rK rN False False (atP a) (atT b)
                           in addVecs t1 t2
                         _ -> panic "Numeric.TensorAD: validated matmul shape"
              go i pBuf tBuf allocBytes =
                if i == m then
                  let primOuts = extractOutputs g pBuf
                      tanOuts = extractOutputs g tBuf
                      stats = SweepStats 1 0 m m allocBytes
                  in Right (primOuts, tanOuts, stats)
                else
                  let p = evalNodePrimal ns inVals pBuf i
                      badP = firstNonFinite p
                  in if badP >= 0 then Left (NonFiniteValue i badP)
                     else
                       let pBuf1 = primListPoke pBuf i p
                           t = evalTan i pBuf1 tBuf
                           badT = firstNonFinite t
                       in if badT >= 0 then Left (NonFiniteDerivative "tangent" i badT)
                          else go (i + 1) pBuf1 (primListPoke tBuf i t)
                                  (satAdd allocBytes (2 * cnBytes (ns V.! i)))
          in if m == 0 then Right ([], [], SweepStats 1 0 0 0 0)
             else go 0 (primListAlloc m) (primListAlloc m) 0

jvp :: Graph -> [T.Tensor Double] -> [T.Tensor Double]
    -> Either TensorADError ([T.Tensor Double], [T.Tensor Double])
jvp g xs vs =
  case jvpWithStats g xs vs of
    Left err -> Left err
    Right (p, t, _) -> Right (p, t)

-- One primal forward sweep plus one reverse sweep computing (F(x), J(x)^T w).
vjpWithStats :: Graph -> [T.Tensor Double] -> [T.Tensor Double]
             -> Either TensorADError ([T.Tensor Double], [T.Tensor Double], SweepStats)
vjpWithStats g xs ws =
  let outShapesV = V.fromList (graphOutputShapes g)
  in case validateArgList "primal" False (gInputShapes g) xs of
       Left err -> Left err
       Right inVals ->
         case validateArgList "cotangent" True outShapesV ws of
           Left err -> Left err
           Right cotVals ->
             let ns = gNodes g
                 m = V.length ns
                 nIns = V.length (gInputShapes g)
                 outs = gOutputs g
                 nOuts = V.length outs
                 -- Primal forward sweep
                 fwd i pBuf adjBuf allocBytes =
                   if i == m then Right (pBuf, adjBuf, allocBytes)
                   else let p = evalNodePrimal ns inVals pBuf i
                            badP = firstNonFinite p
                        in if badP >= 0 then Left (NonFiniteValue i badP)
                           else fwd (i + 1) (primListPoke pBuf i p) (primListPoke adjBuf i Nothing)
                                    (satAdd allocBytes (cnBytes (ns V.! i)))
                 accumSlot slots idx contrib =
                   case primPackedAt slots idx of
                     Nothing -> primListPoke slots idx (Just contrib)
                     Just cur -> primListPoke slots idx (Just (addVecs cur contrib))
                 -- Accumulate cotangent seeds into output nodes (handles repeated outputs).
                 seedLoop j adjBuf allocBytes =
                   if j == nOuts then (adjBuf, allocBytes)
                   else let r = outs V.! j
                            w = cotVals V.! j
                        in seedLoop (j + 1) (accumSlot adjBuf r w)
                                    (satAdd allocBytes (cnBytes (ns V.! r)))
                 initInGrads k buf =
                   if k == nIns then buf else initInGrads (k + 1) (primListPoke buf k Nothing)
                 -- Reverse sweep
                 rev i pBuf adjBuf inBuf derivSteps allocBytes =
                   if i < 0 then Right (inBuf, derivSteps, allocBytes)
                   else case primPackedAt adjBuf i of
                     Nothing -> rev (i - 1) pBuf adjBuf inBuf derivSteps allocBytes
                     Just s ->
                       let badS = firstNonFinite s
                       in if badS >= 0 then Left (NonFiniteDerivative "adjoint" i badS)
                          else
                            let cn = ns V.! i
                                outSh = cnShape cn
                                atP r = primPackedAt pBuf r
                                shOf r = cnShape (ns V.! r)
                                bytesOf r = cnBytes (ns V.! r)
                                checkAccum slots r v =
                                  let nextV = case primPackedAt slots r of
                                                Nothing -> v
                                                Just cur -> addVecs cur v
                                      b = firstNonFinite nextV
                                  in if b >= 0 then Left (NonFiniteDerivative "adjoint" r b)
                                     else Right (primListPoke slots r (Just nextV))
                            in case cnOp cn of
                                 OpInput k ->
                                   let inBuf1 = accumSlot inBuf k s
                                   in rev (i - 1) pBuf adjBuf inBuf1 (derivSteps + 1)
                                          (satAdd allocBytes (8 * (gInputElems g V.! k)))
                                 OpConst _ ->
                                   rev (i - 1) pBuf adjBuf inBuf (derivSteps + 1) allocBytes
                                 OpAdd a b ->
                                   let cA = reduceBroadcastVec outSh (shOf a) s
                                       cB = reduceBroadcastVec outSh (shOf b) s
                                   in case checkAccum adjBuf a cA of
                                        Left e -> Left e
                                        Right adj1 -> case checkAccum adj1 b cB of
                                          Left e -> Left e
                                          Right adj2 -> rev (i - 1) pBuf adj2 inBuf (derivSteps + 1)
                                                            (satAdd allocBytes (bytesOf a + bytesOf b))
                                 OpSub a b ->
                                   let cA = reduceBroadcastVec outSh (shOf a) s
                                       cB = reduceBroadcastVec outSh (shOf b) (negVec s)
                                   in case checkAccum adjBuf a cA of
                                        Left e -> Left e
                                        Right adj1 -> case checkAccum adj1 b cB of
                                          Left e -> Left e
                                          Right adj2 -> rev (i - 1) pBuf adj2 inBuf (derivSteps + 1)
                                                            (satAdd allocBytes (bytesOf a + bytesOf b))
                                 OpMul a b ->
                                   let pA = atP a
                                       pB = atP b
                                       shA = shOf a
                                       shB = shOf b
                                       outEl = cnElems cn
                                       prodA = broadcastBinOp (*) outSh s shB pB outSh outEl
                                       cA = reduceBroadcastVec outSh shA prodA
                                       prodB = broadcastBinOp (*) outSh s shA pA outSh outEl
                                       cB = reduceBroadcastVec outSh shB prodB
                                   in case checkAccum adjBuf a cA of
                                        Left e -> Left e
                                        Right adj1 -> case checkAccum adj1 b cB of
                                          Left e -> Left e
                                          Right adj2 -> rev (i - 1) pBuf adj2 inBuf (derivSteps + 1)
                                                            (satAdd allocBytes (bytesOf a + bytesOf b))
                                 OpNeg a ->
                                   let cA = negVec s
                                   in case checkAccum adjBuf a cA of
                                        Left e -> Left e
                                        Right adj1 -> rev (i - 1) pBuf adj1 inBuf (derivSteps + 1)
                                                          (satAdd allocBytes (bytesOf a))
                                 OpReshape _ a ->
                                   case checkAccum adjBuf a s of
                                     Left e -> Left e
                                     Right adj1 -> rev (i - 1) pBuf adj1 inBuf (derivSteps + 1)
                                                       (satAdd allocBytes (bytesOf a))
                                 OpPermute perm a ->
                                   let cA = permuteVec outSh (invPerm perm) (shOf a) s
                                   in case checkAccum adjBuf a cA of
                                        Left e -> Left e
                                        Right adj1 -> rev (i - 1) pBuf adj1 inBuf (derivSteps + 1)
                                                          (satAdd allocBytes (bytesOf a))
                                 OpSlice start dims a ->
                                   let shA = shOf a
                                       elA = cnElems (ns V.! a)
                                       adj1 = case primPackedAt adjBuf a of
                                                Nothing ->
                                                  let embedded = sliceAccumBuf shA start dims (zerosBuf elA) s
                                                  in primListPoke adjBuf a (Just embedded)
                                                Just cur ->
                                                  let updated = sliceAccumBuf shA start dims (copyVecToBuf cur) s
                                                  in primListPoke adjBuf a (Just updated)
                                   in case primPackedAt adj1 a of
                                        Just v ->
                                          let b = firstNonFinite v
                                          in if b >= 0 then Left (NonFiniteDerivative "adjoint" a b)
                                             else rev (i - 1) pBuf adj1 inBuf (derivSteps + 1)
                                                      (satAdd allocBytes (bytesOf a))
                                        Nothing -> rev (i - 1) pBuf adj1 inBuf (derivSteps + 1) allocBytes
                                 OpSumAxis axis a ->
                                   let shA = shOf a
                                       ext = shA !! axis
                                       cA = expandAxisVec outSh axis ext s
                                   in case checkAccum adjBuf a cA of
                                        Left e -> Left e
                                        Right adj1 -> rev (i - 1) pBuf adj1 inBuf (derivSteps + 1)
                                                          (satAdd allocBytes (bytesOf a))
                                 OpMatMul a b ->
                                   case (shOf a, shOf b) of
                                     ([rM, rK], [_, rN]) ->
                                       let cA = matmulVec rM rN rK False True s (atP b)
                                           cB = matmulVec rK rM rN True False (atP a) s
                                       in case checkAccum adjBuf a cA of
                                            Left e -> Left e
                                            Right adj1 -> case checkAccum adj1 b cB of
                                              Left e -> Left e
                                              Right adj2 -> rev (i - 1) pBuf adj2 inBuf (derivSteps + 1)
                                                                (satAdd allocBytes (bytesOf a + bytesOf b))
                                     _ -> panic "Numeric.TensorAD: validated matmul shape"
                 finalizeGrads k inBuf acc =
                   if k < 0 then Right acc
                   else let sh = gInputShapes g V.! k
                            el = gInputElems g V.! k
                            v = case primPackedAt inBuf k of
                                  Nothing -> zerosVec el
                                  Just gv -> gv
                            bad = firstNonFinite v
                        in if bad >= 0 then Left (NonFiniteDerivative "adjoint" k bad)
                           else finalizeGrads (k - 1) inBuf (wrapTensor sh v : acc)
                 inBuf0 = if nIns == 0 then [] else initInGrads 0 (primListAlloc nIns)
             in if m == 0 then
                  case finalizeGrads (nIns - 1) inBuf0 [] of
                    Left err -> Left err
                    Right gs -> Right ([], gs, SweepStats 1 1 0 0 (gInputBytes g))
                else
                  case fwd 0 (primListAlloc m) (primListAlloc m) 0 of
                    Left err -> Left err
                    Right (pBuf, adjBuf0, fwdBytes) ->
                      let (adjBuf1, seedBytes) = seedLoop 0 adjBuf0 fwdBytes
                      in case rev (m - 1) pBuf adjBuf1 inBuf0 0 seedBytes of
                           Left err -> Left err
                           Right (inBuf1, dSteps, totBytes) ->
                             case finalizeGrads (nIns - 1) inBuf1 [] of
                               Left err -> Left err
                               Right gs ->
                                 Right (extractOutputs g pBuf, gs, SweepStats 1 1 m dSteps totBytes)

vjp :: Graph -> [T.Tensor Double] -> [T.Tensor Double]
    -> Either TensorADError ([T.Tensor Double], [T.Tensor Double])
vjp g xs ws =
  case vjpWithStats g xs ws of
    Left err -> Left err
    Right (p, gs, _) -> Right (p, gs)

-- Scalar-output reverse gradient defined by supplying unit cotangent 1.0 to VJP.
valueGradient :: Graph -> [T.Tensor Double] -> Either TensorADError (Double, [T.Tensor Double])
valueGradient g xs =
  if graphOutputCount g /= 1 then Left (WrongSeedCount "cotangent" 1 (graphOutputCount g))
  else
    let outSh = cnShape (gNodes g V.! (gOutputs g V.! 0))
    in if not (null outSh) then Left (NonScalarOutput 0 outSh)
       else case vjp g xs [scalarTensor 1.0] of
              Left err -> Left err
              Right ([yT], gs) ->
                case T.values yT of
                  [y] -> Right (y, gs)
                  _ -> Left (NonScalarOutput 0 (T.shape yT))
              Right _ -> Left (WrongSeedCount "cotangent" 1 (graphOutputCount g))

-- =========================================================================
-- Human-Readable Error Formatting
-- =========================================================================

showShape :: [Int] -> Str
showShape ds =
  let go [] acc = acc <> "]"
      go [x] acc = acc <> showInt x <> "]"
      go (x:xs) acc = go xs (acc <> showInt x <> ",")
  in go ds "["

formatError :: TensorADError -> Str
formatError err = case err of
  InvalidBudget msg -> "invalid budget: " <> msg
  NodeBudgetExceeded lim got ->
    "node budget exceeded: limit=" <> showInt lim <> " needed=" <> showInt got
  StorageBudgetExceeded ctx lim got ->
    "storage budget exceeded at ref " <> showInt ctx <> ": limit_bytes=" <> showInt lim <> " required_bytes=" <> showInt got
  RankExceeded ctx lim got ->
    "rank exceeded at ref " <> showInt ctx <> ": limit=" <> showInt lim <> " actual=" <> showInt got
  InvalidShape ctx sh ->
    "invalid shape at ref " <> showInt ctx <> ": " <> showShape sh
  SizeOverflow ctx sh ->
    "checked size overflow at ref " <> showInt ctx <> ": " <> showShape sh
  InvalidInputRef node bad count ->
    "invalid input reference at node " <> showInt node <> ": input " <> showInt bad <> " out of [0," <> showInt count <> ")"
  InvalidNodeRef node bad count ->
    "invalid node reference at node " <> showInt node <> ": ref " <> showInt bad <> " out of [0," <> showInt count <> ")"
  InvalidOutputRef pos bad count ->
    "invalid output reference at output " <> showInt pos <> ": ref " <> showInt bad <> " out of [0," <> showInt count <> ")"
  IncompatibleBroadcast node a b ->
    "incompatible broadcast shapes at node " <> showInt node <> ": " <> showShape a <> " vs " <> showShape b
  InvalidReshape node fromSh toSh ->
    "invalid reshape at node " <> showInt node <> ": " <> showShape fromSh <> " -> " <> showShape toSh
  InvalidPermutation node perm r ->
    "invalid permutation at node " <> showInt node <> ": " <> showShape perm <> " for rank " <> showInt r
  InvalidSlice node sh start dims ->
    "invalid slice at node " <> showInt node <> ": shape=" <> showShape sh <> " start=" <> showShape start <> " dims=" <> showShape dims
  InvalidAxis node axis r ->
    "invalid axis at node " <> showInt node <> ": axis=" <> showInt axis <> " for rank " <> showInt r
  InvalidMatMulRank node a b ->
    "invalid matmul rank at node " <> showInt node <> ": " <> showShape a <> " @ " <> showShape b
  InvalidMatMulInner node a b ->
    "incompatible matmul inner dimensions at node " <> showInt node <> ": " <> showShape a <> " @ " <> showShape b
  NonScalarOutput pos sh ->
    "non-scalar output at output " <> showInt pos <> ": " <> showShape sh
  WrongInputCount expN gotN ->
    "wrong input count: expected=" <> showInt expN <> " actual=" <> showInt gotN
  WrongSeedCount kind expN gotN ->
    "wrong " <> kind <> " seed count: expected=" <> showInt expN <> " actual=" <> showInt gotN
  InputShapeMismatch idx expSh actSh ->
    "input shape mismatch at input " <> showInt idx <> ": expected=" <> showShape expSh <> " actual=" <> showShape actSh
  SeedShapeMismatch kind idx expSh actSh ->
    kind <> " seed shape mismatch at index " <> showInt idx <> ": expected=" <> showShape expSh <> " actual=" <> showShape actSh
  NonFiniteConstant node elemIdx ->
    "non-finite constant at node " <> showInt node <> " element " <> showInt elemIdx
  NonFiniteInput kind argIdx elemIdx ->
    "non-finite " <> kind <> " input at index " <> showInt argIdx <> " element " <> showInt elemIdx
  NonFiniteValue node elemIdx ->
    "non-finite primal value at node " <> showInt node <> " element " <> showInt elemIdx
  NonFiniteDerivative kind idx elemIdx ->
    "non-finite " <> kind <> " derivative at index " <> showInt idx <> " element " <> showInt elemIdx
