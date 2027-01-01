module Fhs.MirCheck where
import Fhs.Util
import Fhs.StrMap
import Fhs.Types
import Fhs.Mir
import Fhs.Spec (FExport(..), Memo(..), SpecKey(..), Head(..), headLoc)
import Fhs.IntMap
import Fhs.Syntax (effectLabelNames, effectLabelBit, effectAllMask, qnameMod, splitCanonQName)
import Fhs.Infer (CoreProg, cpTables, cpEffectSig, isTrustedLibrary)
import Fhs.Desugar (tblFcns, tblTypeEnv)
import Fhs.EffectLib (LibraryContract(..), libraryContract)
import Fhs.EffectPrim (PrimEffect(..), primEffect, adapterSymbolMask)
import Fhs.Effects (actionCapWithCtx)

-- =========================================================================
-- MIR Verifier (Rules R1 - R12; runs at both -O0 and -O2)
-- =========================================================================

data InitState
  = Top
  | Def (StrMap MVar)

-- CheckCtx inLoop inRegion allowRet maxFrame
data CheckCtx = CheckCtx Bool Bool Bool Int

ccInLoop :: CheckCtx -> Bool
ccInLoop (CheckCtx l _ _ _) = l

ccInRegion :: CheckCtx -> Bool
ccInRegion (CheckCtx _ r _ _) = r

ccAllowRet :: CheckCtx -> Bool
ccAllowRet (CheckCtx _ _ a _) = a

ccFrame :: CheckCtx -> Int
ccFrame (CheckCtx _ _ _ n) = n

isMirAllocPrim :: Str -> Bool
isMirAllocPrim p =
  strEq p "fast.listSnoc" || strEq p "fast.listReverse" || strEq p "fast.listAppend" || strEq p "fast.listConcatN" || strEq p "fast.listConcat" || strEq p "fast.listAlloc" ||
  strEq p "fast.strAppend" || strEq p "fast.showInt" || strEq p "fast.strAlloc" ||
  strEq p "fast.base64" || strEq p "fast.mediaKernel" || strEq p "fast.matmulF64" || strEq p "fast.schurF64" || strEq p "fast.sparseF64" || strEq p "fast.jacobiF64" || strEq p "fast.jsonColumns" ||
  strEq p "fast.sha2Str" || strEq p "fast.sha2Chunks" || strEq p "fast.sha2Bytes" ||
  strEq p "fast.strToChars" || strEq p "fast.strFromChars" ||
  strEq p "fast.copyPtrToStr" || strEq p "fast.readFile" || strEq p "fast.fileView" || strEq p "fast.fileWindow" || strEq p "fast.hGetLine" || strEq p "fast.hGetContents" ||
  strEq p "fast.allocaBytes" ||
  strEq p "fast.atomic.new" || strEq p "fast.newRef" || strEq p "fast.f32.show" || strEq p "fast.f64.show"

failInFun :: Str -> Str -> Either Str a
failInFun fnName msg =
  Left (strConcat ["internal error: MIR verification failed in ", fnName, ": ", msg])

mtyListEq :: [MTy] -> [MTy] -> Bool
mtyListEq []     []     = True
mtyListEq (x:xs) (y:ys) = mtyEq x y && mtyListEq xs ys
mtyListEq _      _      = False

checkMirProgram :: Int -> MProg -> Either Str ()
checkMirProgram maxFrame (MProg layouts funs mainFn exports) =
  let funMap = smFromList (map (\f -> (mfName f, f)) funs)
  in case checkLayouts layouts (zipIdx layouts) of
       Left err -> Left err
       Right () ->
         case smLookup mainFn funMap of
           Nothing -> Left (strConcat ["internal error: MIR verification failed: entry function '", mainFn, "' not found"])
           Just _  ->
             case checkAllFuns maxFrame layouts funMap funs of
               Left err -> Left err
               Right () ->
                 let roots = mainFn : map (\(FExport _ fn _ _ _) -> fn) exports
                 in case checkFfiSymbols funMap funs exports of
                      Left err -> Left err
                      Right () -> checkEffects Nothing funMap roots

checkLayouts :: [Layout] -> [(Int, Layout)] -> Either Str ()
checkLayouts _       []       = Right ()
checkLayouts layouts (x : xs) =
  case checkLayout layouts x of
    Left err -> Left err
    Right () -> checkLayouts layouts xs

checkLayout :: [Layout] -> (Int, Layout) -> Either Str ()
checkLayout layouts (idx, ly@(Layout nm cons _)) =
  let nLay = length layouts
      checkField (MData i) =
        if i < 0 || i >= nLay || lyBoxed (nth layouts i)
        then Left (strConcat ["internal error: MIR verification failed: layout L", showInt idx, " (", nm, ") invalid value layout L", showInt i])
        else Right ()
      checkField t@(MList _) = checkValidMTy nm layouts t
      checkField t@(MBox _) = checkValidMTy nm layouts t
      checkField (MRef t) =
        case checkField t of
          Left err -> Left err
          Right () ->
            if not (isRegionFree layouts t)
            then Left (strConcat ["internal error: MIR verification failed: Ref contents must be region-free in L", showInt idx])
            else Right ()
      checkField _ = Right ()
      checkFields []     = Right ()
      checkFields (f:fs) = case checkField f of { Left err -> Left err; Right () -> checkFields fs }
      checkCons []           = Right ()
      checkCons ((_, fs):cs) = case checkFields fs of { Left err -> Left err; Right () -> checkCons cs }
  in case (listElement ly, cons) of
       (Just _, [_, (_, [_, MList tailIdx])]) | tailIdx /= idx ->
         failInFun nm "builtin list tail must have the same list layout"
       _ -> checkCons cons

checkAllFuns :: Int -> [Layout] -> StrMap MFun -> [MFun] -> Either Str ()
checkAllFuns _        _       _      []     = Right ()
checkAllFuns maxFrame layouts funMap (f:fs) =
  case checkFun maxFrame layouts funMap f of
    Left err -> Left err
    Right () -> checkAllFuns maxFrame layouts funMap fs

checkFun :: Int -> [Layout] -> StrMap MFun -> MFun -> Either Str ()
checkFun maxFrame layouts funMap fn@(MFun fnName params ret inReg body) =
  case checkValidMTy fnName layouts ret of
    Left err -> Left err
    Right () ->
      let pnames = map mvName params
      in if length (nubStr pnames) /= length pnames
         then failInFun fnName "duplicate parameter name"
         else
           case checkParams fnName layouts params of
             Left err -> Left err
             Right () ->
               let bytes = funFrameBytes layouts fn
               in if bytes > maxFrame
                  then Left (strConcat ["stack frame of ", fnName, " needs ", showInt bytes,
                                        " bytes, which exceeds the stack frame limit ", showInt maxFrame])
                  else
                    let init0 = Def (smFromList (map (\p -> (mvName p, p)) params))
                        ctx0  = CheckCtx False inReg True maxFrame
                    in case checkStmts fnName layouts funMap ret ctx0 init0 body of
                         Left err      -> Left err
                         Right Top     -> Right ()
                         Right (Def _) -> failInFun fnName "missing return or trap on some execution path"

checkParams :: Str -> [Layout] -> [MVar] -> Either Str ()
checkParams _      _       []     = Right ()
checkParams fnName layouts (p:ps) =
  case checkValidMTy fnName layouts (mvTy p) of
    Left err -> Left err
    Right () ->
      case (isScalarMTy (mvTy p), mvSt p) of
        (True,  SParamVal) -> checkParams fnName layouts ps
        (False, SParamRef) -> checkParams fnName layouts ps
        _ -> failInFun fnName (strAppend "invalid parameter storage for " (mvName p))

checkValidMTy :: Str -> [Layout] -> MTy -> Either Str ()
checkValidMTy fnName layouts mty =
  let nLay = length layouts
  in case mty of
       MData i ->
         if i < 0 || i >= nLay then failInFun fnName (strAppend "invalid layout index L" (showInt i))
         else if lyBoxed (nth layouts i) then failInFun fnName (strAppend "MData references boxed layout L" (showInt i))
         else Right ()
       MList i ->
         if i >= 0 && i < nLay && mtyEq (boxedLayoutTy (nth layouts i) i) mty then Right ()
         else failInFun fnName "invalid builtin list layout"
       MBox i ->
         if i < 0 || i >= nLay then failInFun fnName (strAppend "invalid boxed layout index L" (showInt i))
         else if not (lyBoxed (nth layouts i)) || not (mtyEq (boxedLayoutTy (nth layouts i) i) mty) then failInFun fnName (strAppend "invalid MBox representation for L" (showInt i))
         else Right ()
       MRef t ->
         case checkValidMTy fnName layouts t of
           Left err -> Left err
           Right () ->
             if not (isRegionFree layouts t)
             then failInFun fnName "Ref contents must be region-free"
             else Right ()
       _ -> Right ()

checkVarStorage :: Str -> MVar -> Either Str ()
checkVarStorage fnName v =
  case (isScalarMTy (mvTy v), mvSt v) of
    (True,  SReg)      -> Right ()
    (True,  SParamVal) -> Right ()
    (False, SSlot)     -> Right ()
    (False, SParamRef) -> Right ()
    _ -> failInFun fnName (strConcat ["storage class mismatch for variable '", mvName v, "'"])

checkOperand :: Str -> [Layout] -> StrMap MVar -> Operand -> Either Str ()
checkOperand fnName layouts env (OVar v) =
  case checkValidMTy fnName layouts (mvTy v) of
    Left err -> Left err
    Right () ->
      case checkVarStorage fnName v of
        Left err -> Left err
        Right () ->
          case smLookup (mvName v) env of
            Nothing -> failInFun fnName (strConcat ["read of uninitialized variable '", mvName v, "'"])
            Just v0 ->
              if not (mtyEq (mvTy v0) (mvTy v)) || not (storageEq (mvSt v0) (mvSt v))
              then failInFun fnName (strConcat ["variable '", mvName v, "' used with inconsistent type/storage"])
              else Right ()
checkOperand fnName layouts _ (OStrList t _) = checkValidMTy fnName layouts t
checkOperand _ _ _ _ = Right ()

checkOperands :: Str -> [Layout] -> StrMap MVar -> [Operand] -> Either Str ()
checkOperands _      _       _   []       = Right ()
checkOperands fnName layouts env (op:ops) =
  case checkOperand fnName layouts env op of
    Left err -> Left err
    Right () -> checkOperands fnName layouts env ops

mergeInit :: InitState -> InitState -> InitState
mergeInit Top      s        = s
mergeInit s        Top      = s
mergeInit (Def m1) (Def m2) =
  let keep (k, v1) acc =
        case smLookup k m2 of
          Just v2 -> if mvarEq v1 v2 then smInsert k v1 acc else acc
          Nothing -> acc
  in Def (foldl (\a kv -> keep kv a) smEmpty (smToList m1))

checkStmts :: Str -> [Layout] -> StrMap MFun -> MTy -> CheckCtx -> InitState -> [MStmt] -> Either Str InitState
checkStmts _      _       _      _     _   st []     = Right st
checkStmts fnName layouts funMap retTy ctx st (s:ss) =
  case st of
    Top -> failInFun fnName "unreachable statement after terminator"
    Def env ->
      case checkStmt fnName layouts funMap retTy ctx env s of
        Left err  -> Left err
        Right st' -> checkStmts fnName layouts funMap retTy ctx st' ss

checkStmt :: Str -> [Layout] -> StrMap MFun -> MTy -> CheckCtx -> StrMap MVar -> MStmt -> Either Str InitState
checkStmt fnName layouts funMap retTy ctx env stmt =
  case stmt of
    SSet dst rhs ->
      case checkValidMTy fnName layouts (mvTy dst) of
        Left err -> Left err
        Right () ->
          case checkVarStorage fnName dst of
            Left err -> Left err
            Right () ->
              case mvSt dst of
                SParamVal -> failInFun fnName (strConcat ["cannot write to parameter '", mvName dst, "'"])
                SParamRef -> failInFun fnName (strConcat ["cannot write to borrowed aggregate parameter '", mvName dst, "'"])
                _ ->
                  let ops = rhsOperands rhs
                  in case checkOperands fnName layouts env ops of
                       Left err -> Left err
                       Right () ->
                         if not (isScalarMTy (mvTy dst)) &&
                            any (\op -> case op of { OVar v -> strEq (mvName v) (mvName dst); _ -> False }) ops
                         then failInFun fnName (strConcat ["aggregate destination '", mvName dst, "' aliases rhs operand"])
                         else
                           case checkRhs fnName layouts funMap ctx dst rhs of
                             Left err -> Left err
                             Right () ->
                               case smLookup (mvName dst) env of
                                 Just v0 ->
                                   if not (mtyEq (mvTy v0) (mvTy dst)) || not (storageEq (mvSt v0) (mvSt dst))
                                   then failInFun fnName (strConcat ["variable '", mvName dst, "' redefined with different type/storage"])
                                   else Right (Def (smInsert (mvName dst) dst env))
                                 Nothing -> Right (Def (smInsert (mvName dst) dst env))

    SIf cond t e ->
      case checkOperand fnName layouts env cond of
        Left err -> Left err
        Right () ->
          if not (mtyEq (operandMTy cond) MBool)
          then failInFun fnName (strAppend "SIf condition must have type bool, got " (showMTy (operandMTy cond)))
          else
            case checkStmts fnName layouts funMap retTy ctx (Def env) t of
              Left err  -> Left err
              Right stT ->
                case checkStmts fnName layouts funMap retTy ctx (Def env) e of
                  Left err  -> Left err
                  Right stE -> Right (mergeInit stT stE)

    SSwitch scr alts def ->
      case checkOperand fnName layouts env scr of
        Left err -> Left err
        Right () ->
          if not (mtyEq (operandMTy scr) MInt)
          then failInFun fnName (strAppend "SSwitch scrutinee must have type i64, got " (showMTy (operandMTy scr)))
          else
            let tags = map fst alts
            in if length (nubInt tags) /= length tags || any (\t -> t < 0) tags
               then failInFun fnName "SSwitch has duplicate or negative tags"
               else
                 case checkStmts fnName layouts funMap retTy ctx (Def env) def of
                   Left err    -> Left err
                   Right defSt -> checkSwitchAlts fnName layouts funMap retTy ctx env alts defSt

    SLoop body ->
      let loopCtx = CheckCtx True (ccInRegion ctx) (ccAllowRet ctx) (ccFrame ctx)
      in case checkStmts fnName layouts funMap retTy loopCtx (Def env) body of
           Left err      -> Left err
           Right Top     -> Right Top
           Right (Def _) -> failInFun fnName "loop body falls through without return, trap, or continue"

    SContinue ->
      if ccInLoop ctx then Right Top
      else failInFun fnName "continue outside loop"

    SRegion cap dst body ->
      case checkOperand fnName layouts env cap of
        Left err -> Left err
        Right () ->
          if not (mtyEq (operandMTy cap) MInt)
          then failInFun fnName (strAppend "SRegion capacity must have type i64, got " (showMTy (operandMTy cap)))
          else
            case checkValidMTy fnName layouts (mvTy dst) of
              Left err -> Left err
              Right () ->
                case checkVarStorage fnName dst of
                  Left err -> Left err
                  Right () ->
                    case mvSt dst of
                      SParamVal -> failInFun fnName (strConcat ["cannot write SRegion result to parameter '", mvName dst, "'"])
                      SParamRef -> failInFun fnName (strConcat ["cannot write SRegion result to parameter '", mvName dst, "'"])
                      _ ->
                        if not (isRegionFree layouts (mvTy dst))
                        then failInFun fnName (strConcat ["value of type ", showMTy (mvTy dst), " escapes region"])
                        else
                          let bodyCtx = CheckCtx False True False (ccFrame ctx)
                          in case checkStmts fnName layouts funMap retTy bodyCtx (Def env) body of
                               Left err  -> Left err
                               Right Top -> Right Top
                               Right (Def envBody) ->
                                 case smLookup (mvName dst) envBody of
                                   Nothing -> failInFun fnName (strConcat ["SRegion body fails to initialize result '", mvName dst, "'"])
                                   Just v1 ->
                                     if not (mvarEq v1 dst)
                                     then failInFun fnName (strConcat ["SRegion result '", mvName dst, "' type/storage mismatch"])
                                     else Right (Def (smInsert (mvName dst) dst env))

    SReturn op ->
      if not (ccAllowRet ctx) then failInFun fnName "return is not allowed inside SRegion"
      else
        case checkOperand fnName layouts env op of
          Left err -> Left err
          Right () ->
            if not (mtyEq (operandMTy op) retTy)
            then failInFun fnName (strConcat ["return type mismatch: expected ", showMTy retTy, ", got ", showMTy (operandMTy op)])
            else Right Top

    STrap _ -> Right Top

    SPanic op ->
      case checkOperand fnName layouts env op of
        Left err -> Left err
        Right () ->
          if not (mtyEq (operandMTy op) MStr)
          then failInFun fnName (strAppend "SPanic message must have type str, got " (showMTy (operandMTy op)))
          else Right Top

    SExit op ->
      case checkOperand fnName layouts env op of
        Left err -> Left err
        Right () ->
          if not (mtyEq (operandMTy op) MInt)
          then failInFun fnName (strAppend "SExit code must have type i64, got " (showMTy (operandMTy op)))
          else Right Top

checkSwitchAlts :: Str -> [Layout] -> StrMap MFun -> MTy -> CheckCtx -> StrMap MVar -> [(Int, [MStmt])] -> InitState -> Either Str InitState
checkSwitchAlts _      _       _      _     _   _   []            acc = Right acc
checkSwitchAlts fnName layouts funMap retTy ctx env ((_, ss):rs) acc =
  case checkStmts fnName layouts funMap retTy ctx (Def env) ss of
    Left err -> Left err
    Right st -> checkSwitchAlts fnName layouts funMap retTy ctx env rs (mergeInit acc st)

checkRhs :: Str -> [Layout] -> StrMap MFun -> CheckCtx -> MVar -> MRhs -> Either Str ()
checkRhs fnName layouts funMap ctx dst rhs =
  case rhs of
    RAtom op ->
      if mtyEq (operandMTy op) (mvTy dst) then Right ()
      else failInFun fnName (strConcat ["RAtom type mismatch for '", mvName dst, "'"])

    RPrim p ops ->
      if isMirAllocPrim p && not (ccInRegion ctx)
      then failInFun fnName (strConcat ["allocation outside of any region in primitive '", p, "'"])
      else checkPrimRhs fnName layouts dst p (map operandMTy ops)

    RParallel mode callee w n captures ->
      case smLookup callee funMap of
        Just worker ->
          let args = map operandMTy captures
              capSize t = if passByVal layouts t then max 8 (mtySize layouts t) else 8
              element (MList i) | i >= 0 && i < length layouts = listElement (nth layouts i)
              element _ = Nothing
              input = if parReadsList mode then element (operandMTy n)
                      else if mtyEq (operandMTy n) MInt then Just MInt else Nothing
              validSize = case (mode, w, n) of
                            (ParChannel, OInt 2, OInt 2) -> True
                            (ParChannel, _, _) -> False
                            _ -> mtyEq (operandMTy w) MInt
              retOK = if parReduces mode then mtyEq (mvTy dst) MInt && mtyEq (mfRet worker) MInt
                      else case element (mvTy dst) of
                             Just t -> mtyEq t (mfRet worker)
                             _ -> False
              sigOK = case input of
                        Just MStr | parReadsWindows mode -> mtyListEq (MStr : MInt : args) (map mvTy (mfParams worker))
                        Just t -> not (parReadsWindows mode) && mtyListEq (t : args) (map mvTy (mfParams worker))
                        _ -> False
              frame = sum (map capSize args) + (if parReadsList mode then 16 else 0)
          in if not (ccInRegion ctx) then failInFun fnName "parallel allocation outside of any region"
             else if not validSize || not retOK || not sigOK then failInFun fnName "parallel worker signature mismatch"
             else if not (isRegionFree layouts (mfRet worker)) then Left "parallel worker result must be region-free"
             else if any (containsRef layouts []) (operandMTy n : args) then Left "parallel worker cannot capture Ref"
             else if parReadsWindows mode && windowScratchBytes + 63 > ccFrame ctx
             then Left "parallel window buffer exceeds the stack frame limit"
             else if frame > ccFrame ctx then Left "parallel captures exceed the stack frame limit"
             else checkEffects (Just mode) funMap [callee]
        _ -> failInFun fnName "unknown worker or invalid parallel result"

    RCall callee ops ->
      case smLookup callee funMap of
        Nothing -> failInFun fnName (strConcat ["call to unknown MIR function '", callee, "'"])
        Just cfn ->
          if mfInRegion cfn && not (ccInRegion ctx)
          then failInFun fnName (strConcat ["call to region-allocating function '", callee, "' outside of any region"])
          else
            let expArgs = map mvTy (mfParams cfn)
                gotArgs = map operandMTy ops
            in if not (mtyListEq gotArgs expArgs) || not (mtyEq (mfRet cfn) (mvTy dst))
               then failInFun fnName (strConcat ["call to '", callee, "' type/arity mismatch"])
               else Right ()

    RCon layIdx tag ops ->
      if layIdx < 0 || layIdx >= length layouts
      then failInFun fnName (strAppend "RCon invalid layout L" (showInt layIdx))
      else
        let Layout _ cons boxed = nth layouts layIdx
        in if boxed then failInFun fnName (strAppend "RCon used on boxed layout L" (showInt layIdx))
           else if tag < 0 || tag >= length cons
                then failInFun fnName (strConcat ["RCon invalid tag ", showInt tag, " for L", showInt layIdx])
                else
                  let (_, fTys) = nth cons tag
                  in if not (mtyEq (mvTy dst) (MData layIdx)) || not (mtyListEq (map operandMTy ops) fTys)
                     then failInFun fnName (strConcat ["RCon type/arity mismatch for L", showInt layIdx, "#", showInt tag])
                     else Right ()

    RAlloc layIdx tag ops ->
      if not (ccInRegion ctx)
      then failInFun fnName "allocation outside of any region"
      else if layIdx < 0 || layIdx >= length layouts
           then failInFun fnName (strAppend "RAlloc invalid layout L" (showInt layIdx))
           else
             let Layout _ cons boxed = nth layouts layIdx
             in if not boxed then failInFun fnName (strAppend "RAlloc used on non-boxed layout L" (showInt layIdx))
                else if tag < 0 || tag >= length cons
                     then failInFun fnName (strConcat ["RAlloc invalid tag ", showInt tag, " for L", showInt layIdx])
                     else
                       let (_, fTys) = nth cons tag
                       in if not (mtyEq (mvTy dst) (boxedLayoutTy (nth layouts layIdx) layIdx)) || not (mtyListEq (map operandMTy ops) fTys)
                          then failInFun fnName (strConcat ["RAlloc type/arity mismatch for L", showInt layIdx, "#", showInt tag])
                          else Right ()

    RConstCell layIdx tag ->
      if layIdx < 0 || layIdx >= length layouts
      then failInFun fnName (strAppend "RConstCell invalid layout L" (showInt layIdx))
      else
        let Layout _ cons boxed = nth layouts layIdx
        in if not boxed then failInFun fnName (strAppend "RConstCell used on non-boxed layout L" (showInt layIdx))
           else if tag < 0 || tag >= length cons
                then failInFun fnName (strConcat ["RConstCell invalid tag ", showInt tag, " for L", showInt layIdx])
                else
                  let (_, fTys) = nth cons tag
                  in if not (null fTys) || not (mtyEq (mvTy dst) (boxedLayoutTy (nth layouts layIdx) layIdx))
                     then failInFun fnName (strConcat ["RConstCell requires nullary boxed constructor for L", showInt layIdx, "#", showInt tag])
                     else Right ()

    RField op tag fIdx ->
      let checkLay layIdx expBoxed =
            if layIdx < 0 || layIdx >= length layouts
            then failInFun fnName (strAppend "RField invalid layout L" (showInt layIdx))
            else
              let Layout _ cons boxed = nth layouts layIdx
              in if (boxed && not expBoxed) || (not boxed && expBoxed) then failInFun fnName "RField boxedness mismatch"
                 else if tag < 0 || tag >= length cons
                      then failInFun fnName (strAppend "RField invalid tag " (showInt tag))
                      else
                        let (_, fTys) = nth cons tag
                        in if fIdx < 0 || fIdx >= length fTys
                           then failInFun fnName (strAppend "RField invalid field index " (showInt fIdx))
                           else if not (mtyEq (mvTy dst) (nth fTys fIdx))
                                then failInFun fnName "RField destination type mismatch"
                                else Right ()
      in case operandMTy op of
           MData layIdx -> checkLay layIdx False
           MList layIdx -> checkLay layIdx True
           MBox  layIdx -> checkLay layIdx True
           _            -> failInFun fnName "RField scrutinee must be MData or MBox"

    RTag op ->
      case operandMTy op of
        MList _ -> if mtyEq (mvTy dst) MInt then Right () else failInFun fnName "list tag must be i64"
        MData layIdx ->
          if layIdx >= 0 && layIdx < length layouts then
            if not (mtyEq (mvTy dst) MInt) then failInFun fnName "RTag destination must be i64" else Right ()
          else failInFun fnName "RTag invalid layout"
        MBox layIdx ->
          if layIdx >= 0 && layIdx < length layouts then
            if not (mtyEq (mvTy dst) MInt) then failInFun fnName "RTag destination must be i64" else Right ()
          else failInFun fnName "RTag invalid layout"
        _ -> failInFun fnName "RTag scrutinee must be MData or MBox"

-- R11. Borrow immutable data until join, including recursive structures.
-- Reject Ref even inside a tuple, list or recursive constructor.
containsRef :: [Layout] -> [Int] -> MTy -> Bool
containsRef layouts seen ty =
  let fields i = not (elem i seen) &&
                 any (\(_, ts) -> any (containsRef layouts (i : seen)) ts) (lyCons (nth layouts i))
  in case ty of
       MRef _ -> True
       MData i -> fields i
       MBox i -> fields i
       MList i -> fields i
       _ -> False

-- Fail closed. Even a pure signature may hide an FFI call or a destructive
-- builder. The error flag is read-only during a scope (IO sequencing).
channelPrim :: Str -> Bool
channelPrim p = strEq p "fast.channelSend" || strEq p "fast.channelReceive" || strEq p "fast.channelReceived" ||
                strEq p "fast.channelBatch" || strEq p "fast.channelLane"

workerPrim :: ParMode -> Str -> Bool
workerPrim mode p =
  strEq p "fast.binaryRead" ||
  isWidePrim p ||
  elemStr p ["+", "-", "*", "quot", "rem", "neg", "==", "/=", "<", "<=", ">", ">=",
             "fast.andI", "fast.orI", "fast.xorI", "fast.shlI", "fast.shrI", "fast.ashrI",
             "fast.umulHigh", "fast.uquot", "fast.urem", "fast.ult", "fast.ule", "fast.ugt", "fast.uge",
             "fast.f32.toBits", "fast.f32.fromBits", "fast.f64.toBits", "fast.f64.fromBits",
             "fast.mask32", "fast.ctpop", "fast.cttz", "fast.ctlz",
             "fast.strLen", "fast.strAt", "fast.strSlice", "fast.strEq", "fast.strCmp",
             "fast.listSpan", "fast.packedAt", "fast.listSlice", "fast.reduceInt", "fast.decimalBits", "fast.selectInt",
             "fast.strAtKnown", "fast.packedAtKnown", "fast.packedAtForward",
             "fast.ioHasErr", "fast.ioZero", "fast.zeroVal"] ||
  (case mode of
     ParChannel -> channelPrim p || (isAtomicPrim p && not (strEq p "fast.atomic.new"))
     _ -> False) ||
  (case floatPrim p of
     Just (_, FPRead) -> False
     Just (_, FPPrint) -> False
     Just (_, FPShow) -> False
     Just _ -> True
     Nothing -> False)

-- Walk the specialized call graph, including mutually recursive helpers.
-- No path may enter the shared allocator or write through a captured value.
-- Nothing denotes the owner, including all foreign export roots. Even
-- hand-written _primitive declarations must not bypass channel scoping.
checkEffects :: Maybe ParMode -> StrMap MFun -> [Str] -> Either Str ()
checkEffects mode funMap roots = checkEffectsFor False mode funMap roots

-- Safe compilation is deliberately closed over the primitive vocabulary.
-- A new runtime entry requires review before it can join this subset.
safePrim :: Str -> Bool
safePrim p =
  isWidePrim p ||
  elemStr p ["+", "-", "*", "quot", "rem", "neg", "==", "/=", "<", "<=", ">", ">=",
             "fast.andI", "fast.orI", "fast.xorI", "fast.shlI", "fast.shrI", "fast.ashrI",
             "fast.umulHigh", "fast.uquot", "fast.urem", "fast.ult", "fast.ule", "fast.ugt", "fast.uge",
             "fast.f32.toBits", "fast.f32.fromBits", "fast.f64.toBits", "fast.f64.fromBits",
             "fast.newRef", "fast.readRef", "fast.writeRef", "fast.ioHasErr",
             "fast.printInt", "fast.putInt", "fast.putStr", "fast.putChar", "fast.flush",
             "fast.mask32", "fast.ctpop", "fast.cttz", "fast.ctlz",
             "fast.strLen", "fast.strAt", "fast.strSlice", "fast.strEq", "fast.strCmp",
             "fast.strAppend", "fast.showInt", "fast.selectInt", "fast.strAtKnown"] ||
  (case floatPrim p of
     Just (_, FPBinary _) -> True
     Just (_, FPCompare _) -> True
     Just (_, FPNeg) -> True
     Just (_, FPAbs) -> True
     Just (_, FPSqrt) -> True
     Just (_, FPFromInt) -> True
     Just (_, FPConvert) -> True
     Just (_, FPTruncate) -> True
     Just (_, FPParse) -> True
     Just (_, FPPrint) -> True
     Just (_, FPShow) -> True
     _ -> False)

checkSafeProgram :: MProg -> Either Str ()
checkSafeProgram (MProg _ funs entry exports) =
  let allowedExport (FExport _ _ ret args isIO) =
        not isIO && strEq ret "i64" && all (strEq "i64") args
      roots = entry : map (\(FExport _ fn _ _ _) -> fn) exports
      funMap = smFromList (map (\f -> (mfName f, f)) funs)
  in if not (all allowedExport exports)
     then Left "--safe requires i64 foreign exports without IO results"
     else checkEffectsFor True Nothing funMap roots

checkEffectsFor :: Bool -> Maybe ParMode -> StrMap MFun -> [Str] -> Either Str ()
checkEffectsFor safe mode funMap roots =
  let worker = case mode of { Just _ -> True; Nothing -> False }
      allowed p = if safe then safePrim p else case mode of { Just m -> workerPrim m p; Nothing -> not (channelPrim p) }
      bad fn p = if safe then Left (strConcat ["--safe rejects ", p, " in ", fn])
                 else if worker then Left (strConcat ["unsafe parallel worker: ", p, " in ", fn])
                 else Left (strConcat ["channel operation outside withChannel in ", fn])
      -- Finish one body before visiting another function. Mutual tail
      -- calls between visit and walk retained a frame per MIR statement
      -- across the entire call graph on Win64.
      visit _ [] = Right ()
      visit seen (fn:todo) =
        if smMember fn seen then visit seen todo
        else case smLookup fn funMap of
               Nothing -> failInFun fn "unknown callee during effect checking"
               Just f ->
                 case scan fn todo f of
                   Left err -> Left err
                   Right more -> visit (smInsert fn () seen) more
      scan fn todo f =
        if worker && mfInRegion f then bad fn "region access"
        else walk fn todo (mfBody f)
      walk _ todo [] = Right todo
      walk fn todo (s:ss) =
        case s of
          SSet _ (RCall g _) -> walk fn (g : todo) ss
          SSet _ (RPrim p _) | not (allowed p) -> bad fn p
          SSet _ (RParallel _ _ _ _ _) | safe -> bad fn "parallel scope"
          SSet _ (RParallel _ _ _ _ _) | worker -> bad fn "nested parallelism"
          SSet _ (RAlloc _ _ _) | worker -> bad fn "allocation"
          SRegion _ _ bs -> if worker then bad fn "withRegion" else walk fn todo (bs ++ ss)
          SExit _ | worker -> bad fn "exit"
          SIf _ t e -> walk fn todo (t ++ e ++ ss)
          SSwitch _ as d -> walk fn todo (concatMap snd as ++ d ++ ss)
          SLoop bs -> walk fn todo (bs ++ ss)
          _ -> walk fn todo ss
  in visit smEmpty roots

-- R12. Recheck actual operations against the original action bounds.
-- Keys come from the specialization memo, before names are sanitized. The
-- two maps are ephemeral verifier data. They never enter MProg or LLVM.
-- Adapter roles, native privileges and user callback resets are stored
-- separately from the capability mask so new capabilities never alias them.
data MirRole
  = RoleInherit
  | RoleUser
  | RoleLibrary Int
  | RoleNative Int

data MirContext
  = CtxUser
  | CtxLibrary Int
  | CtxNative Int

data ContextStep
  = StepDenied Int
  | StepOkUser
  | StepOkLibrary Int
  | StepOkNative Int

stepContext :: MirContext -> ContextStep
stepContext CtxUser = StepOkUser
stepContext (CtxLibrary t) = StepOkLibrary t
stepContext (CtxNative t) = StepOkNative t

data MirRows = MirRows (StrMap ActionCap) (StrMap MirRole)

mirContextEq :: MirContext -> MirContext -> Bool
mirContextEq CtxUser CtxUser = True
mirContextEq (CtxLibrary a) (CtxLibrary b) = a == b
mirContextEq (CtxNative a) (CtxNative b) = a == b
mirContextEq _ _ = False

mirCapValidIn :: Int -> Int -> Bool
mirCapValidIn knownMask mask = mask >= 0 && andI mask (xorI (-1) knownMask) == 0

mirNativeTagValid :: Int -> Bool
mirNativeTagValid tag =
  tag == 2 || tag == 4 || tag == 8 || tag == 16 || tag == 32 || tag == 34 || tag == 128

mirRowPlan :: Str -> CoreProg -> Memo -> MirRows
mirRowPlan prefix cp (Memo buckets _) =
  let tbl = cpTables cp
      sources = tblFcns tbl
      -- An adapter must have both an installed definition and an exact
      -- entry in the library table. An import of a C symbol is not enough.
      known (g, (loc@(SLoc src _ _), _)) files =
        if smMember src files || not (isTrustedLibrary prefix g loc) then files
        else smInsert src () files
      paths = foldl (flip known) smEmpty (smToList sources)
      role g mask =
        let native = case qnameMod (splitCanonQName g) of
              Just m -> elemStr m ["Network.Socket", "System.Time", "System.Clock", "Crypto.Random",
                                  "System.CPU", "System.Process", "System.Posix", "System.DurableLog",
                                  "System.SharedMemory", "Foreign.ForeignPtr", "Foreign.StablePtr"]
              _ -> False
        in if native then RoleNative mask else RoleLibrary mask
      declared g =
        case cpEffectSig cp g of
          Just (Scheme _ ctx ty) ->
            let (ps,r) = tyArrows ty
                cap = actionCapWithCtx ctx ty
                wrapped = case r of
                  TCon "$Effect" _ -> False
                  _ -> isRepFunTy (tblTypeEnv tbl) r
            -- A World worker or function-backed newtype is applied to
            -- further arguments during specialization. Its enclosing
            -- action supplies the bound, as with open rows.
            in if any (tyEq tyWorld) ps || (case cap of { CapKnown 0 -> wrapped; _ -> False })
               then CapUnrestricted else cap
          Nothing -> CapUnrestricted
      add (MirRows bounds roles) (SpecKey _ _ h _, fn) =
        case h of
          HGlobal g _ ->
            let (installed, contract) = case smLookup g sources of
                  Just (loc@(SLoc src _ _), _) ->
                    (smMember src paths, if isTrustedLibrary prefix g loc then libraryContract g else LibraryUnclassified)
                  Nothing -> (False, LibraryUnclassified)
                bound = case contract of
                  LibraryUnclassified -> declared g
                  LibraryPolymorphic _ -> CapUnrestricted
                  LibraryFixed mask -> CapKnown mask
                bounds1 = case bound of
                  CapUnrestricted -> bounds
                  CapKnown _ -> smInsert fn bound bounds
                roles1 = if not installed then smInsert fn RoleUser roles
                         else case contract of
                           LibraryFixed mask | mask > 0 -> smInsert fn (role g mask) roles
                           LibraryPolymorphic mask | mask > 0 -> smInsert fn (role g mask) roles
                           _ -> roles
            in MirRows bounds1 roles1
          _ -> case headLoc h of
                 SLoc src _ _ -> if strNull src || smMember src paths then MirRows bounds roles
                                 else MirRows bounds (smInsert fn RoleUser roles)
  in foldl (foldl add) (MirRows smEmpty smEmpty) (smVals buckets)

-- Unclassified primitives (PrimUnknown) fail closed under every bound,
-- including unrestricted IO. Legitimate masks are checked within knownMask.
mirRowAllowsIn :: Int -> ActionCap -> PrimEffect -> Bool
mirRowAllowsIn _ _ PrimUnknown = False
mirRowAllowsIn knownMask CapUnrestricted (PrimKnown required) =
  mirCapValidIn knownMask required
mirRowAllowsIn knownMask (CapKnown allowed) (PrimKnown required) =
  mirCapValidIn knownMask allowed && mirCapValidIn knownMask required &&
  andI allowed required == required

mirRowAllows :: ActionCap -> PrimEffect -> Bool
mirRowAllows = mirRowAllowsIn effectAllMask

-- An unauthenticated callback (RoleUser) loses the caller's privileges.
-- Helpers (RoleInherit) only inherit an existing context. Entering a
-- native adapter also checks its public contract, even if the caller is
-- allowed raw Foreign.
mirNextContextIn :: Int -> ActionCap -> MirContext -> MirRole -> ContextStep
mirNextContextIn knownMask allowed context role =
  case role of
    RoleInherit -> stepContext context
    RoleUser -> StepOkUser
    RoleLibrary tag ->
      if tag <= 0 || not (mirCapValidIn knownMask tag) then StepDenied tag
      else case context of
             CtxUser ->
               if mirRowAllowsIn knownMask allowed (PrimKnown tag)
               then StepOkLibrary tag
               else StepDenied tag
             _ -> stepContext context
    RoleNative tag ->
      if not (mirNativeTagValid tag) || not (mirCapValidIn knownMask tag) then StepDenied tag
      else if mirRowAllowsIn knownMask allowed (PrimKnown tag)
           then StepOkNative tag
           else StepDenied tag

mirNextContext :: ActionCap -> MirContext -> MirRole -> ContextStep
mirNextContext = mirNextContextIn effectAllMask

-- fd = -1 denotes a dynamic handle. Under a fixed-descriptor wrapper its
-- origin is known even after passing it through generic handle helpers.
mirHandleMask :: MirContext -> Int -> PrimEffect
mirHandleMask context fd =
  if fd >= 0 then PrimKnown (if fd <= 2 then 1 else 2)
  else case context of
         CtxLibrary tag | tag == 1 || tag == 2 -> PrimKnown tag
         CtxNative tag  | tag == 1 || tag == 2 -> PrimKnown tag
         _ -> PrimKnown 3

-- The POSIX "close" symbol is used by two different adapters. Every
-- other static import must match its complete interface, including IPC.
mirImportMask :: MirContext -> Int -> PrimEffect
mirImportMask context symbolMask =
  case context of
    CtxNative tag | mirNativeTagValid tag && symbolMask /= 0 &&
                    (symbolMask == tag || (symbolMask == 20 && (tag == 4 || tag == 16))) ->
      PrimKnown tag
    _ -> PrimKnown 128

mirPhysicalMask :: MirContext -> Str -> [Operand] -> PrimEffect
mirPhysicalMask context p args =
  case primEffect p of
    PrimUnknown -> PrimUnknown
    PrimKnown need ->
      let (native, tag) = case context of
            CtxUser -> (False, 0)
            CtxLibrary t -> (False, t)
            CtxNative t -> (True, t)
          ref = (tag == 2 || tag == 8 || tag == 32 || tag == 34 || tag == 128) &&
                (strEq p "fast.newRef" || strEq p "fast.readRef" || strEq p "fast.writeRef")
          scratch = need == 128 && not (strEq p "fast.refToAddr" || strEq p "fast.addrToRef")
          host = (tag == 4 || tag == 8) && strEq p "fast.hostPlatform"
      in if need == 3 then
           mirHandleMask context (case args of { OInt n : _ -> n; _ -> -1 })
         else if tag == 2 && strEq p "fast.getErrno" then PrimKnown 2
         else if native && strStartsWith "fast." p && (scratch || ref || host) then PrimKnown tag
         else PrimKnown need

-- Traverse every syntactic path, including generated tail loops, without
-- recursive calls between functions. The visited key includes authority.
-- Reaching a helper from a trusted path cannot clear its obligations when
-- it is also used from an untrusted call site.
checkMirRows :: MirRows -> MProg -> Either Str ()
checkMirRows (MirRows bounds roles) (MProg _ functions entry exports) =
  let funMap = smFromList (map (\f -> (mfName f,f)) functions)
      exported = smFromList (map (\(FExport name fn _ _ io) -> (name,(fn,io))) exports)
      addRoot (unres, known) (fn, bound) =
        case bound of
          CapUnrestricted -> (fn : unres, known)
          CapKnown mask ->
            let prev = case imLookup mask known of { Just ns -> ns; Nothing -> [] }
            in (unres, imInsert mask (fn:prev) known)
      named m f = case smLookup (mfName f) bounds of
        Just cap -> addRoot m (mfName f, cap)
        Nothing -> m
      declared fn = case smLookup fn bounds of { Just b -> b; Nothing -> CapUnrestricted }
      external m (FExport _ fn _ _ io) = addRoot m (fn, if io then declared fn else CapKnown 0)
      (unresRoots, knownGroups) = foldl external (foldl named (addRoot ([], imEmpty) (entry, declared entry)) functions) exports
      check [] = Right ()
      check ((allowed, ns):rest) =
        case walkMirRows funMap roles exported allowed ns of
          Left reason -> Left reason
          Right () -> check rest
      allGroups = (if null unresRoots then [] else [(CapUnrestricted, unresRoots)]) ++
                  map (\(m, ns) -> (CapKnown m, ns)) (imToList knownGroups)
  in if smSize funMap /= length functions then Left "duplicate MIR function name in effect check"
     else check allGroups

walkMirRows :: StrMap MFun -> StrMap MirRole -> StrMap (Str,Bool) -> ActionCap -> [Str] -> Either Str ()
walkMirRows funMap roles exported allowed roots =
  let denied fn req op =
        case req of
          PrimUnknown ->
            failInFun fn (strConcat ["undeclared effect in MIR: ", op, " [unknown primitive]"])
          PrimKnown mask ->
            let missing = filter (\label -> andI mask (effectLabelBit label) /= 0 &&
                                            case allowed of
                                              CapUnrestricted -> False
                                              CapKnown a -> andI a (effectLabelBit label) == 0) effectLabelNames
            in failInFun fn (strConcat ["undeclared effect in MIR: ", op, " [", strJoin ", " missing, "]"])
      visit _ [] = Right ()
      visit seen ((fn, context):todo) =
        let role = case smLookup fn roles of { Just r -> r; Nothing -> RoleInherit }
            prior = case smLookup fn seen of { Just xs -> xs; Nothing -> [] }
        in case mirNextContext allowed context role of
             StepDenied tag -> denied fn (PrimKnown tag) "library operation"
             stepOk ->
               let active = case stepOk of
                     StepOkUser -> CtxUser
                     StepOkLibrary t -> CtxLibrary t
                     StepOkNative t -> CtxNative t
                     StepDenied _ -> CtxUser
               in if elemBy mirContextEq active prior then visit seen todo
                  else case smLookup fn funMap of
                    Nothing -> failInFun fn "unknown MIR effect target"
                    Just f -> case walk fn active todo (mfBody f) of
                      Left err -> Left err
                      Right more -> visit (smInsert fn (active:prior) seen) more
      walk _ _ todo [] = Right todo
      walk fn context todo (s:ss) =
        let step req op next =
              if mirRowAllows allowed req then walk fn context next ss else denied fn req op
        in case s of
          SSet _ (RCall g _) -> walk fn context ((g, context):todo) ss
          SSet _ (RParallel mode g _ _ _) ->
            step (PrimKnown (case mode of { ParChannel -> 256; _ -> 0 })) "parallel scope" ((g, CtxUser):todo)
          SSet _ (RPrim p _) | strStartsWith "ffi.dyn:" p ->
            -- The address can come from a cast. Recheck all local exports
            -- under the caller's bound, without granting adapter privileges.
            let targets = map (\(_, (g,_)) -> (g, CtxUser)) (smToList exported)
            in step (PrimKnown 128) p (targets ++ todo)
          SSet _ (RPrim p args) | strStartsWith "ffi.call:" p ->
            case splitSepChar ':' (strDrop 9 p) of
              [name,_,_] ->
                case smLookup name exported of
                  -- Only an exact re-import of a pure export can omit
                  -- Foreign. In both cases follow the actual target too.
                  Just (target, io) -> step (PrimKnown (if io then 128 else 0)) p ((target, CtxUser):todo)
                  Nothing -> step (mirImportMask context (adapterSymbolMask name)) p todo
              _ -> failInFun fn "malformed MIR effect import"
          SSet _ (RPrim p args) -> step (mirPhysicalMask context p args) p todo
          SRegion _ _ bs -> walk fn context todo (bs ++ ss)
          SIf _ t e -> walk fn context todo (t ++ e ++ ss)
          SSwitch _ as d -> walk fn context todo (concatMap snd as ++ d ++ ss)
          SLoop bs -> walk fn context todo (bs ++ ss)
          SExit _ -> step (PrimKnown 32) "exit" todo
          _ -> walk fn context todo ss
  in visit smEmpty (map (\fn -> (fn, CtxUser)) roots)

checkPrimRhs :: Str -> [Layout] -> MVar -> Str -> [MTy] -> Either Str ()
checkPrimRhs fnName layouts dst p argTys =
  if strEq p "fast.listSnoc" || strEq p "fast.listReverse" || strEq p "fast.listSpan" || strEq p "fast.packedAt" || strEq p "fast.packedAtKnown" || strEq p "fast.packedAtForward" ||
     strEq p "fast.listAppend" || strEq p "fast.listConcatN" || strEq p "fast.listConcat" || strEq p "fast.listSlice" || strEq p "fast.listAlloc" || strEq p "fast.listPoke" ||
     strEq p "fast.sha2Bytes" || strEq p "fast.sha2Chunks" ||
     strEq p "fast.strToChars" || strEq p "fast.strFromChars" || strEq p "fast.reduceInt" || strEq p "fast.sparseF64" ||
     strEq p "fast.tryZipInt" || strEq p "fast.tryAffineInt" || strEq p "fast.blockRows" then
    let listElem i = listElement (nth layouts i)
        valid =
          if strEq p "fast.listSnoc" then
            case argTys of
              [MInt, t@(MList i), x] -> mtyEq (mvTy dst) t && (case listElem i of { Just et -> mtyEq et x; Nothing -> False })
              _ -> False
          else if strEq p "fast.listConcatN" then
            case mvTy dst of
              t@(MList _) -> not (null argTys) && all (\at -> mtyEq at t) argTys
              _ -> False
          else if strEq p "fast.listConcat" then
            case argTys of
              [MList i] -> case listElem i of { Just t@(MList _) -> mtyEq (mvTy dst) t; _ -> False }
              _ -> False
          else if strEq p "fast.listPoke" then
            case argTys of
              [t@(MList i), MInt, x] -> mtyEq (mvTy dst) t && (case listElem i of { Just et -> mtyEq et x; Nothing -> False })
              _ -> False
          else if strEq p "fast.listSlice" then
            case argTys of
              [t@(MList _), MInt, MInt] -> mtyEq (mvTy dst) t
              _ -> False
          else if strEq p "fast.listAppend" then
            case argTys of
              [t@(MList _), t2@(MList _)] -> mtyEq t t2 && mtyEq (mvTy dst) t
              _ -> False
          else if strEq p "fast.listAlloc" then
            case argTys of
              [MInt] -> case mvTy dst of { MList _ -> True; _ -> False }
              _ -> False
          else if strEq p "fast.sha2Bytes" || strEq p "fast.sha2Chunks" then
            let et = if strEq p "fast.sha2Bytes" then MInt else MStr
            in case argTys of
              [MInt, MList i] -> mtyEq (mvTy dst) MStr && (case listElem i of { Just t -> mtyEq t et; _ -> False })
              _ -> False
          else if strEq p "fast.sparseF64" then
            let contains i ty = case listElem i of { Just t -> mtyEq t ty; Nothing -> False }
            in case argTys of
              [MInt, MInt, MInt, MInt, MList r, MList c, MList v, MList b] ->
                contains r MInt && contains c MInt && contains v (MFloat F64) &&
                contains b (MFloat F64) && mtyEq (mvTy dst) (MList v)
              _ -> False
          else if strEq p "fast.blockRows" then
            case argTys of { [MInt] -> mtyEq (mvTy dst) MInt; _ -> False }
          else if strEq p "fast.tryZipInt" || strEq p "fast.tryAffineInt" then
            case argTys of
              MList i:MList j:MList k:rest | all (mtyEq MInt) rest &&
                length rest == (if strEq p "fast.tryZipInt" then 4 else 9) ->
                i == j && j == k && mtyEq (mvTy dst) MInt && (case listElem i of { Just MInt -> True; _ -> False })
              _ -> False
          else if strEq p "fast.packedAtForward" then
            case argTys of
              [MList i, MInt] -> mtyEq (mvTy dst) MInt && (case listElem i of { Just MInt -> True; _ -> False })
              _ -> False
          else if strEq p "fast.reduceInt" then
            case argTys of
              [MList i, MInt] -> mtyEq (mvTy dst) MInt && (case listElem i of { Just MInt -> True; _ -> False })
              _ -> False
          else if strEq p "fast.packedAt" || strEq p "fast.packedAtKnown" then
            case argTys of
              [MList i, MInt] -> case listElem i of { Just et -> mtyEq et (mvTy dst); Nothing -> False }
              _ -> False
          else if strEq p "fast.listReverse" then
            case argTys of
              [t@(MList _)] -> mtyEq (mvTy dst) t
              _ -> False
          else if strEq p "fast.listSpan" then
            case argTys of
              [MList _] -> mtyEq (mvTy dst) MInt
              _ -> False
          else if strEq p "fast.strToChars" then
            case argTys of
              [MStr] -> case mvTy dst of { MList i -> case listElem i of { Just MInt -> True; _ -> False }; _ -> False }
              _ -> False
          else
            case argTys of
              [MList i] -> mtyEq (mvTy dst) MStr && (case listElem i of { Just MInt -> True; _ -> False })
              _ -> False
    in if valid then Right () else failInFun fnName (strAppend p " type mismatch")
  else if strEq p "fast.newRef" then
    case argTys of
      [et, MUnit] ->
        if not (mtyEq (mvTy dst) (MRef et)) then failInFun fnName "fast.newRef destination type mismatch"
        else if not (isRegionFree layouts et) then failInFun fnName "Ref contents must be region-free"
        else Right ()
      _ -> failInFun fnName "fast.newRef type mismatch"
  else if strEq p "fast.readRef" then
    case argTys of
      [MRef et, MUnit] ->
        if not (mtyEq (mvTy dst) et) then failInFun fnName "fast.readRef destination type mismatch"
        else if not (isRegionFree layouts et) then failInFun fnName "Ref contents must be region-free"
        else Right ()
      _ -> failInFun fnName "fast.readRef type mismatch"
  else if strEq p "fast.writeRef" then
    case argTys of
      [MRef et, vt, MUnit] ->
        if not (mtyEq vt et) || not (mtyEq (mvTy dst) MUnit) then failInFun fnName "fast.writeRef type mismatch"
        else if not (isRegionFree layouts et) then failInFun fnName "Ref contents must be region-free"
        else Right ()
      _ -> failInFun fnName "fast.writeRef type mismatch"
  else if strEq p "fast.ioZero" || strEq p "fast.zeroVal" then
    case argTys of
      [MUnit] -> Right ()
      _ -> failInFun fnName (strAppend p " type mismatch")
  else if strEq p "fast.refToAddr" then
    case argTys of
      [MRef et] ->
        if not (mtyEq (mvTy dst) MInt) then failInFun fnName "fast.refToAddr destination type mismatch"
        else if not (isRegionFree layouts et) then failInFun fnName "Ref contents must be region-free"
        else Right ()
      _ -> failInFun fnName "fast.refToAddr type mismatch"
  else if strEq p "fast.addrToRef" then
    case argTys of
      [MInt] ->
        case mvTy dst of
          MRef et | isRegionFree layouts et -> Right ()
          _ -> failInFun fnName "fast.addrToRef destination type mismatch"
      _ -> failInFun fnName "fast.addrToRef type mismatch"
  else if strStartsWith "ffi.call:" p || strStartsWith "ffi.dyn:" p || strStartsWith "ffi.addr:" p then
    checkFfiPrim fnName p dst argTys
  else if any (\t -> not (isScalarMTy t)) argTys then
    failInFun fnName (strConcat ["aggregate reference cannot be passed to primitive '", p, "'"])
  else
    case primSig p of
      Nothing -> failInFun fnName (strConcat ["unknown primitive '", p, "'"])
      Just (expArgs, expRet) ->
        if not (mtyListEq argTys expArgs) || not (mtyEq (mvTy dst) expRet)
        then failInFun fnName (strConcat ["primitive '", p, "' type mismatch"])
        else Right ()

ffiDescMTy :: Str -> Maybe MTy
ffiDescMTy d =
  if strEq d "f32" then Just (MFloat F32)
  else if strEq d "f64" then Just (MFloat F64)
  else if strEq d "bool" then Just MBool
  else if strEq d "void" then Just MUnit
  else if strEq d "i8s" || strEq d "i8u" || strEq d "i16s" || strEq d "i16u" ||
          strEq d "i32s" || strEq d "i32u" || strEq d "i64" || strEq d "ptr" then Just MInt
  else Nothing

-- Opaque-pointer LLVM accepts calls whose types disagree with the actual
-- definition. Check the internal side of each wrapper and require one C ABI
-- per external name before the emitter deduplicates its declarations.
checkFfiSymbols :: StrMap MFun -> [MFun] -> [FExport] -> Either Str ()
checkFfiSymbols funMap funs exports =
  let valid name =
        let start c = isAlpha c || c == '_'
            rest c = start c || isDigit c
        in not (strNull name) && start (strAt name 0) && all rest (strToChars name) &&
           not (smMember name funMap || strStartsWith "fast_rt_" name ||
                strStartsWith "fh_" name || strEq name "fast_main" || strEq name "main")
      reserved name =
        strStartsWith "_" name || elemStr name
          ["read", "write", "open", "close", "lseek", "fork", "execve", "waitpid", "environ",
           "memcpy", "memmove", "memset", "memcmp", "bcmp", "mmap", "munmap",
           "MultiByteToWideChar", "WideCharToMultiByte", "CompareStringOrdinal", "VirtualAlloc",
           "CreateProcessW", "CloseHandle", "WaitForSingleObject", "GetExitCodeProcess"]
      matches d t = case ffiDescMTy d of { Just mt -> mtyEq mt t; Nothing -> False }
      compatible fn ret args io =
        let expected = if io then args ++ ["void"] else args
            actual = map mvTy (mfParams fn)
        in not (mfInRegion fn || elemStr "void" args) && matches ret (mfRet fn) &&
           length expected == length actual && all (\(d, t) -> matches d t) (zip expected actual)
      collect acc s =
        case s of
          SSet _ (RPrim p _) | strStartsWith "ffi.call:" p || strStartsWith "ffi.addr:" p -> p : acc
          SIf _ t f -> foldl collect (foldl collect acc t) f
          SSwitch _ alts def -> foldl (\a (_, bs) -> foldl collect a bs) (foldl collect acc def) alts
          SLoop bs -> foldl collect acc bs
          SRegion _ _ bs -> foldl collect acc bs
          _ -> acc
      imports seen [] = Right ()
      imports seen (p:ps) =
        let body = strDrop 9 p
        in if strStartsWith "ffi.addr:" p then
             if valid body then imports seen ps else failInFun body "invalid or reserved foreign symbol"
           else case splitSepChar ':' body of
             [name, r, args] ->
               let sig = strConcat [r, ":", args]
               in if not (valid name) then failInFun name "invalid or reserved foreign symbol"
                  else case smLookup name seen of
                    Just prev | not (strEq prev sig) -> failInFun name "conflicting foreign signatures"
                    _ -> imports (smInsert name sig seen) ps
             _ -> failInFun p "malformed FFI primitive"
      wrappers seen [] = imports seen (foldl (\a f -> foldl collect a (mfBody f)) [] funs)
      wrappers seen (FExport name target ret args io : es) =
        if not (valid name) || reserved name then failInFun name "invalid or reserved foreign export"
        else if smMember name seen then failInFun name "duplicate foreign export"
        else case smLookup target funMap of
          Just fn | compatible fn ret args io ->
            wrappers (smInsert name (strConcat [ret, ":", strJoin "," args]) seen) es
          _ -> failInFun name "foreign export ABI mismatch"
  in wrappers smEmpty exports

splitSepChar :: Char -> Str -> [Str]
splitSepChar sep s =
  let n = strLen s
      go i start acc =
        if i >= n then reverse (strSlice s start (n - start) : acc)
        else if strAt s i == sep then go (i + 1) (i + 1) (strSlice s start (i - start) : acc)
        else go (i + 1) start acc
  in if n == 0 then [] else go 0 0 []

checkFfiPrim :: Str -> Str -> MVar -> [MTy] -> Either Str ()
checkFfiPrim fnName p dst argTys =
  if strStartsWith "ffi.addr:" p then
    if null argTys && mtyEq (mvTy dst) MInt then Right ()
    else failInFun fnName (strAppend p " type mismatch")
  else if strStartsWith "ffi.call:" p then
    case splitSepChar ':' (strDrop 9 p) of
      [_, retD, argsD] ->
        let argDs = if strNull argsD then [] else splitSepChar ',' argsD
            checkOne (d, t) = case ffiDescMTy d of { Just et -> mtyEq et t; Nothing -> False }
        in case ffiDescMTy retD of
             Just rt | length argDs == length argTys && all checkOne (zip argDs argTys) && mtyEq (mvTy dst) rt -> Right ()
             _ -> failInFun fnName (strAppend p " type mismatch")
      _ -> failInFun fnName (strAppend "malformed FFI primitive: " p)
  else
    case splitSepChar ':' (strDrop 8 p) of
      [retD, argsD] ->
        let argDs = "ptr" : (if strNull argsD then [] else splitSepChar ',' argsD)
            checkOne (d, t) = case ffiDescMTy d of { Just et -> mtyEq et t; Nothing -> False }
        in case ffiDescMTy retD of
             Just rt | length argDs == length argTys && all checkOne (zip argDs argTys) && mtyEq (mvTy dst) rt -> Right ()
             _ -> failInFun fnName (strAppend p " type mismatch")
      _ -> failInFun fnName (strAppend "malformed FFI dynamic primitive: " p)

primSig :: Str -> Maybe ([MTy], MTy)
primSig p | strStartsWith "fast.atomic." p = atomicSig (strDrop 12 p)
primSig p | strStartsWith "fast.wide." p = wideSig (strDrop 10 p)
primSig p =
  if strEq p "+" || strEq p "-" || strEq p "*" || strEq p "quot" || strEq p "rem" ||
     strEq p "fast.andI" || strEq p "fast.orI" || strEq p "fast.xorI" ||
     strEq p "fast.shlI" || strEq p "fast.shrI" || strEq p "fast.ashrI" ||
     strEq p "fast.umulHigh" || strEq p "fast.uquot" || strEq p "fast.urem"
  then Just ([MInt, MInt], MInt)
  else if strEq p "neg" || strEq p "fast.intIdentity" then Just ([MInt], MInt)
  else if strEq p "fast.selectInt" then Just ([MBool,MInt,MInt], MInt)
  else if strEq p "==" || strEq p "/=" || strEq p "<" || strEq p "<=" || strEq p ">" || strEq p ">=" ||
          strEq p "fast.ult" || strEq p "fast.ule" || strEq p "fast.ugt" || strEq p "fast.uge"
  then Just ([MInt, MInt], MBool)
  else if strEq p "fast.f64.toBits"   then Just ([MFloat F64], MInt)
  else if strEq p "fast.f64.fromBits" then Just ([MInt], MFloat F64)
  else if strEq p "fast.f32.toBits"   then Just ([MFloat F32], MInt)
  else if strEq p "fast.f32.fromBits" then Just ([MInt], MFloat F32)
  else if strEq p "fast.mask32"     then Just ([MStr, MInt, MInt, MInt], MInt)
  else if elemStr p ["fast.ctpop", "fast.cttz", "fast.ctlz"] then Just ([MInt], MInt)
  else if strEq p "fast.binaryRead" then Just ([MStr, MInt, MInt], MInt)
  else if strEq p "fast.binarySame" then Just ([MStr, MStr], MBool)
  else if strEq p "fast.binaryWrite" then Just ([MStr, MInt, MInt, MInt], MStr)
  else if strEq p "fast.base64" then Just ([MInt, MStr], MStr)
  else if strEq p "fast.schurF64" then Just ([MInt, MInt, MInt, MInt, MStr], MStr)
  else if strEq p "fast.jacobiF64" then Just ([MInt, MInt, MInt, MInt, MStr], MStr)
  else if strEq p "fast.mediaKernel" then Just ([MInt, MStr, MStr], MStr)
  else if strEq p "fast.mediaInto" then Just ([MInt, MStr, MStr, MStr, MUnit], MInt)
  else if strEq p "fast.matmulF64" then Just ([MInt, MInt, MInt, MInt, MStr, MStr], MStr)
  else if strEq p "fast.jsonColumns" then Just ([MStr, MStr, MStr], MStr)
  else if strEq p "fast.sha2Str" then Just ([MInt, MStr], MStr)
  else if strEq p "fast.copyStrToPtr" then Just ([MInt, MStr, MUnit], MUnit)
  else if strEq p "fast.copyPtrToStr" then Just ([MInt, MInt, MUnit], MStr)
  else if strEq p "fast.strLen"     then Just ([MStr], MInt)
  else if strEq p "fast.strAt" || strEq p "fast.strAtKnown" then Just ([MStr, MInt], MInt)
  else if strEq p "fast.strSlice"   then Just ([MStr, MInt, MInt], MStr)
  else if strEq p "fast.strEq"      then Just ([MStr, MStr], MBool)
  else if strEq p "fast.strCmp"     then Just ([MStr, MStr], MInt)
  else if strEq p "fast.strAppend"  then Just ([MStr, MStr], MStr)
  else if strEq p "fast.showInt"    then Just ([MInt], MStr)
  else if strEq p "fast.strAlloc"   then Just ([MInt], MStr)
  else if strEq p "fast.strPoke"    then Just ([MStr, MInt, MInt], MStr)
  else if strEq p "fast.strCopy"    then Just ([MStr, MInt, MStr], MStr)
  else if strEq p "fast.printInt"   then Just ([MInt, MUnit], MUnit)
  else if strEq p "fast.channelSend" then Just ([MInt, MUnit], MInt)
  else if strEq p "fast.channelLane" then Just ([MInt, MUnit], MInt)
  else if strEq p "fast.channelBatch" then Just ([MInt, MInt, MInt, MInt, MInt, MUnit], MInt)
  else if strEq p "fast.channelReceive" || strEq p "fast.channelReceived" then Just ([MUnit], MInt)
  else if strEq p "fast.readInt"    then Just ([MUnit], MInt)
  else if strEq p "fast.putStr"     then Just ([MInt, MStr, MUnit], MUnit)
  else if strEq p "fast.putInt"     then Just ([MInt, MInt, MUnit], MUnit)
  else if strEq p "fast.putChar"    then Just ([MInt, MInt, MUnit], MUnit)
  else if strEq p "fast.flush"      then Just ([MUnit], MUnit)
  else if strEq p "fast.openOut"    then Just ([MStr, MUnit], MInt)
  else if strEq p "fast.openMode"   then Just ([MStr, MInt, MUnit], MInt)
  else if strEq p "fast.close" || strEq p "fast.hFlush" || strEq p "fast.setErrno" then Just ([MInt, MUnit], MUnit)
  else if strEq p "fast.hGetChar" || strEq p "fast.hLookAhead" || strEq p "fast.hTell" ||
          strEq p "fast.hFileSize" || strEq p "fast.hGetBuf" || strEq p "fast.allocaBytes" ||
          strEq p "fast.cstrLen" ||
          strEq p "fast.peekI8" || strEq p "fast.peekI16" || strEq p "fast.peekI32" || strEq p "fast.peekI64" ||
          strEq p "fast.peekU8" || strEq p "fast.peekU16" || strEq p "fast.peekU32" then Just ([MInt, MUnit], MInt)
  else if strEq p "fast.peekF32"    then Just ([MInt, MUnit], MFloat F32)
  else if strEq p "fast.peekF64"    then Just ([MInt, MUnit], MFloat F64)
  else if strEq p "fast.pokeI8" || strEq p "fast.pokeI16" || strEq p "fast.pokeI32" || strEq p "fast.pokeI64" then Just ([MInt, MInt, MUnit], MUnit)
  else if strEq p "fast.pokeF32"    then Just ([MInt, MFloat F32, MUnit], MUnit)
  else if strEq p "fast.pokeF64"    then Just ([MInt, MFloat F64, MUnit], MUnit)
  else if strEq p "fast.copyMem" || strEq p "fast.moveMem" || strEq p "fast.fillMem" || strEq p "fast.hSetBuf" then Just ([MInt, MInt, MInt, MUnit], MUnit)
  else if strEq p "fast.hSeek"      then Just ([MInt, MInt, MInt, MUnit], MInt)
  else if strEq p "fast.hGetLine" || strEq p "fast.hGetContents" then Just ([MInt, MUnit], MStr)
  else if strEq p "fast.hIsEOF" || strEq p "fast.hIsSeekable" || strEq p "fast.hIsOpen" ||
          strEq p "fast.hIsReadable" || strEq p "fast.hIsWritable" then Just ([MInt, MUnit], MBool)
  else if strEq p "fast.getErrno" || strEq p "fast.ioErrKind" || strEq p "fast.ioErrHandle" then Just ([MUnit], MInt)
  else if strEq p "fast.ioTryEnter" || strEq p "fast.ioTryExit" || strEq p "fast.ioClearErr" then Just ([MUnit], MUnit)
  else if strEq p "fast.ioHasErr"   then Just ([MUnit], MBool)
  else if strEq p "fast.ioRaise"    then Just ([MInt, MInt, MStr, MStr, MStr, MUnit], MUnit)
  else if strEq p "fast.ioErrLoc" || strEq p "fast.ioErrMsg" || strEq p "fast.ioErrFile" then Just ([MUnit], MStr)
  else if strEq p "fast.fileExists" then Just ([MStr, MUnit], MBool)
  else if strEq p "fast.readFile" || strEq p "fast.fileView" || strEq p "fast.fileWindow" then Just ([MStr, MUnit], MStr)
  else if strEq p "fast.argCount" || strEq p "fast.hostPlatform" then Just ([MUnit], MInt)
  else if strEq p "fast.argAt"      then Just ([MInt, MUnit], MStr)
  else if strEq p "fast.envHas"     then Just ([MStr, MUnit], MBool)
  else if strEq p "fast.envGet"     then Just ([MStr, MUnit], MStr)
  else if strEq p "fast.procReset"  then Just ([MUnit], MUnit)
  else if strEq p "fast.procArg"    then Just ([MStr, MUnit], MUnit)
  else if strEq p "fast.procRun"    then Just ([MUnit], MInt)
  else if strEq p "fast.decimalBits" then Just ([MInt, MStr], MInt)
  else case floatPrim p of
         Just (w, op) -> Just (floatPrimSig w op)
         Nothing      -> Nothing

-- =========================================================================
-- Built-in Self-Test for --selftest-mircheck (Rules R1-R12 and export wrappers)
-- =========================================================================

runOneSelfTest :: (Str, Either Str (), Str) -> IO ()
runOneSelfTest (name, res, expect) =
  case res of
    Right () -> die (strConcat ["mircheck selftest FAILED (", name, "): unexpectedly accepted"])
    Left msg ->
      if strContains expect msg
      then return ()
      else die (strConcat ["mircheck selftest FAILED (", name, "): expected '", expect, "', got: ", msg])

selfTestMirCheck :: IO ()
selfTestMirCheck = do
  let pairLayout = Layout "Pair" [("Pair", [MInt, MInt])] False
      listLayout = Layout "ListInt" [("Nil", []), ("Cons", [MInt, MBox 0])] True
      p0 = MVar "p0" MInt SParamVal
      x0 = MVar "x0" MInt SReg
      u0 = MVar "u0" MInt SReg
      a0 = MVar "a0" (MData 0) SSlot
      pa = MVar "pa" (MData 0) SParamRef
      l0 = MVar "l0" (MBox 0) SReg
      l1 = MVar "l1" (MBox 0) SReg
      r0 = MVar "r0" (MRef (MBox 0)) SReg

      progR1 = MProg [listLayout]
                 [MFun "bad_r1" [] MInt False
                   [ SSet a0 (RCon 0 0 [])
                   , SReturn (OInt 0)
                   ]] "bad_r1" []
      progR2 = MProg [] [MFun "bad_r2" [p0] MInt False [SSet p0 (RAtom (OInt 1)), SReturn (OVar p0)]] "bad_r2" []
      progR3 = MProg [] [MFun "bad_r3" [] MInt False [SReturn (OVar u0)]] "bad_r3" []
      progR4 = MProg [] [MFun "bad_r4" [] MInt False [SSet x0 (RAtom (OInt 1))]] "bad_r4" []
      progR4b = MProg [] [MFun "bad_r4b" [] MInt False [SReturn (OInt 0), SSet x0 (RAtom (OInt 1))]] "bad_r4b" []
      idAgg  = MFun "idAgg" [pa] (MData 0) False [SReturn (OVar pa)]
      badR5  = MFun "bad_r5" [] (MData 0) False
                 [ SSet a0 (RCon 0 0 [OInt 1, OInt 2])
                 , SSet a0 (RCall "idAgg" [OVar a0])
                 , SReturn (OVar a0)
                 ]
      progR5 = MProg [pairLayout] [idAgg, badR5] "bad_r5" []
      progR6 = MProg [pairLayout]
                 [MFun "bad_r6" [] (MData 0) False
                   [ SSet a0 (RCon 0 0 [OInt 1, OInt 2])
                   , SReturn (OVar a0)
                   ]] "bad_r6" []
      progR7a = MProg [] [MFun "bad_r7a" [] MInt False [SContinue]] "bad_r7a" []
      progR7b = MProg []
                  [MFun "bad_r7b" [] MInt False
                    [ SRegion (OInt 1024) x0 [SReturn (OInt 1)]
                    , SReturn (OVar x0)
                    ]] "bad_r7b" []
      progR7c = MProg []
                  [MFun "bad_r7c" [p0] MInt False
                    [ SSwitch (OVar p0) [(0, [SReturn (OInt 1)]), (0, [SReturn (OInt 2)])] [SReturn (OInt 3)]
                    ]] "bad_r7c" []
      progR8 = MProg [listLayout]
                 [MFun "bad_r8" [] (MBox 0) False
                   [ SSet l0 (RConstCell 0 0)
                   , SSet l1 (RAlloc 0 1 [OInt 1, OVar l0])
                   , SReturn (OVar l1)
                   ]] "bad_r8" []
      progR9 = MProg [listLayout]
                 [MFun "bad_r9" [] (MBox 0) False
                   [ SRegion (OInt 1024) l1
                       [ SSet l0 (RConstCell 0 0)
                       , SSet l1 (RAlloc 0 1 [OInt 1, OVar l0])
                       ]
                   , SReturn (OVar l1)
                   ]] "bad_r9" []
      progR10 = MProg [listLayout]
                  [MFun "bad_r10" [] MInt True
                    [ SSet l0 (RConstCell 0 0)
                    , SSet r0 (RPrim "fast.newRef" [OVar l0, OUnit])
                    , SReturn (OInt 0)
                    ]] "bad_r10" []

      parList = Layout "[Int]" [("[]", []), (":", [MInt, MList 0])] True
      parDst = MVar "ys" (MList 0) SReg
      entry mode w = MFun "launch" [] MInt True
                     [ SSet parDst (RParallel mode "worker" (OInt w) (OInt 2) [])
                     , SReturn (OInt 0)
                     ]
      hidden = MFun "hidden" [] MInt False
                 [SSet x0 (RPrim "fast.readInt" [OUnit]), SReturn (OVar x0)]
      worker = MFun "worker" [p0] MInt False
                 [SSet x0 (RCall "hidden" []), SReturn (OVar x0)]
      progR11a = MProg [parList] [entry ParRange 2, worker, hidden] "launch" []
      progR11b = MProg [parList] [entry ParChannel 1, worker, hidden] "launch" []
      progR11c = MProg [] [MFun "owner" [] MInt False
                  [SSet x0 (RPrim "fast.channelReceive" [OUnit]), SReturn (OVar x0)]] "owner" []

      tests =
        [ ("R1 boxed-as-MData",       checkMirProgram 65536 progR1,  "MData references boxed layout")
        , ("R2 write-to-param",       checkMirProgram 65536 progR2,  "cannot write to parameter")
        , ("R3 uninitialized-read",   checkMirProgram 65536 progR3,  "uninitialized")
        , ("R4 missing-return",       checkMirProgram 65536 progR4,  "missing return")
        , ("R4b unreachable-stmt",    checkMirProgram 65536 progR4b, "unreachable statement after terminator")
        , ("R5 aggregate-aliasing",   checkMirProgram 65536 progR5,  "aliases")
        , ("R6 frame-limit",          checkMirProgram 8     progR6,  "exceeds the stack frame limit")
        , ("R7a continue-no-loop",    checkMirProgram 65536 progR7a, "continue outside loop")
        , ("R7b return-in-region",    checkMirProgram 65536 progR7b, "return is not allowed inside SRegion")
        , ("R7c dup-switch-tags",     checkMirProgram 65536 progR7c, "SSwitch has duplicate or negative tags")
        , ("R8 alloc-outside",        checkMirProgram 65536 progR8,  "allocation outside of any region")
        , ("R9 region-escape",        checkMirProgram 65536 progR9,  "escapes region")
        , ("R10 ref-region-boxed",    checkMirProgram 65536 progR10, "Ref contents must be region-free")
        , ("R11a transitive I/O",     checkMirProgram 65536 progR11a, "unsafe parallel worker: fast.readInt")
        , ("R11b channel arity",      checkMirProgram 65536 progR11b, "parallel worker signature mismatch")
        , ("R11c escaped endpoint",   checkMirProgram 65536 progR11c, "channel operation outside withChannel")
        ]
  let exported ret args io =
        checkMirProgram 65536 (MProg [] [MFun "step" [p0] MInt False [SReturn (OVar p0)]]
                               "step" [FExport "hs_step" "step" ret args io])
      wrappers =
        [ ("export result", exported "bool" ["i64"] False, "foreign export ABI mismatch")
        , ("export parameter", exported "i64" ["f64"] False, "foreign export ABI mismatch")
        , ("export arity", exported "i64" [] False, "foreign export ABI mismatch")
        , ("export world", exported "i64" ["i64"] True, "foreign export ABI mismatch")
        ]
  case exported "i64" ["i64"] False of
    Left err -> die err
    Right () -> return ()
  -- Exercise the row visitor directly, independently of source rejection,
  -- ABI checks, the worker allowlist and the order of MIR optimizations.
  let runRows cap roles funcs es =
        checkMirRows (MirRows (smFromList [("call", cap)]) (smFromList roles))
                     (MProg [] funcs "call" es)
      call name = SSet x0 (RCall name [])
      block name body = MFun name [] MInt False (body ++ [SReturn (OInt 0)])
      root = block "call"
      prim op args = SSet x0 (RPrim op args)
      guarded = block "adapter" [call "scratch"]
      clock = block "scratch" [prim "ffi.call:clock_gettime:i32s:i32s,ptr" [OInt 0,OInt 4]]
      trusted = [("adapter", RoleNative 8)]
      testRows cap body = runRows cap [] [root body] []
      rowTests =
        [ ("R11d channel lane", checkMirProgram 65536
             (MProg [] [root [prim "fast.channelLane" [OInt 1,OUnit]]] "call" []), "channel operation outside")
        , ("R11e window stdout", checkEffects (Just ParWindowSum)
             (smFromList [("call",root [call "log"]),("log",block "log"
               [SSet (MVar "out" MUnit SReg) (RPrim "fast.printInt" [OInt 1,OUnit])])]) ["call"],
             "unsafe parallel worker: fast.printInt")
        , ("R11f window C ABI", checkEffects (Just ParWindowSum)
             (smFromList [("call",root [prim "ffi.call:_Z4sendi:i32s:i32s" [OInt 1]])]) ["call"],
             "unsafe parallel worker: ffi.call:")
        , ("R12a pure export", runRows CapUnrestricted [] [root [], hidden]
             [FExport "hs_read" "hidden" "i64" [] False], "fast.readInt")
        , ("R12b indirect worker", runRows (CapKnown 2) [] [root [SSet parDst
             (RParallel ParRange "worker" (OInt 2) (OInt 1) [])], worker, hidden] [], "fast.readInt")
        , ("R12c region loop", testRows (CapKnown 1) [SRegion (OInt 64) x0
             [SLoop [SSwitch (OInt 1) [] [SIf (OBool False) [SExit (OInt 0)] []]]]], "Process")
        , ("R12d forged clock", runRows (CapKnown 8) [] [root [call "scratch"], clock] [], "Foreign")
        , ("R12e dynamic import", testRows (CapKnown 8) [prim "ffi.dyn:i64:" [OInt 0]], "Foreign")
        , ("R12f unknown primitive", testRows CapUnrestricted [prim "fast.unreviewed" []], "fast.unreviewed")
        , ("R12g shared callee", runRows (CapKnown 8) trusted
             [root [call "scratch",call "adapter"], guarded, clock] [], "Foreign")
        , ("R12h callback resets trust", runRows (CapKnown 8) (("scratch", RoleUser):trusted)
             [root [call "adapter"], guarded, clock] [], "Foreign")
        , ("R12i C re-entry", runRows (CapKnown 130) [] [root [prim "ffi.call:hs_read:i64:" []], hidden]
             [FExport "hs_read" "hidden" "i64" [] True], "fast.readInt")
        , ("R12j state", testRows (CapKnown 0) [prim "fast.readRef" [OVar r0,OUnit]], "State")
        , ("R12k mutual recursion", runRows (CapKnown 8) [] [root [call "a"],
             block "a" [call "b"], block "b" [call "a",call "hidden"], hidden] [], "Console")
        , ("R12l forged output", testRows (CapKnown 2) [prim "fast.putInt" [OInt 1,OInt 4,OUnit]], "Console")
        , ("R12m missing target", testRows (CapKnown 0) [call "absent"], "unknown MIR effect target")
        , ("R12n duplicate target", runRows (CapKnown 0) [] [root [], root []] [], "duplicate MIR function")
        , ("R12o named pure boundary", checkMirRows (MirRows (smFromList [("hidden", CapKnown 0)]) smEmpty)
             (MProg [] [root [call "hidden"], hidden] "call" []), "Console")
        , ("R12p foreign is not clock", runRows (CapKnown 128) trusted
             [root [call "adapter"], guarded, clock] [], "Clock")
        , ("R12q mangled C++ import", testRows (CapKnown 4) [prim "ffi.call:_Z4sendi:i32s:i32s" [OInt 1]], "Foreign")
        , ("R12r unrecognized native symbol", runRows (CapKnown 8) trusted [root [call "adapter"],
             block "adapter" [prim "ffi.call:clock_gettimeX:i32s:i32s,ptr" [OInt 0,OInt 4]]] [], "Foreign")
        , ("R12s invalid native grant", runRows (CapKnown 0) [("call", RoleNative 0)] [root []] [], "library operation")
        , ("R12t IO export re-import", runRows (CapKnown 0) [] [root [prim "ffi.call:hs_zero:i64:" []], block "zero" []]
             [FExport "hs_zero" "zero" "i64" [] True], "Foreign")
        , ("R12u dynamic C re-entry", runRows (CapKnown 128) [] [root [prim "ffi.dyn:i64:" [OInt 0]], hidden]
             [FExport "hs_read" "hidden" "i64" [] True], "fast.readInt")
        ]
  case runRows (CapKnown 8) trusted [root [call "adapter"], guarded, clock] [] of
    Left err -> die err
    Right () -> return ()
  case runRows (CapKnown 8) trusted [root [call "adapter"], block "adapter" [prim "fast.unreviewed" []]] [] of
    Left err | strContains "fast.unreviewed" err -> return ()
    _ -> die "trusted adapter failed to reject unknown primitive"
  case runRows (CapKnown 0) [("call", RoleNative 512)] [root []] [] of
    Left err | strContains "library operation" err -> return ()
    _ -> die "invalid 10th-bit native grant was not rejected"
  let checks = tests ++ wrappers ++ rowTests
      count = showInt (length checks)
  mapM_ runOneSelfTest checks
  putStrLn (strConcat ["mircheck selftest: ", count, "/", count, " rejected as expected"])
