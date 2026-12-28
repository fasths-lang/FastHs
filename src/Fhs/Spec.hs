module Fhs.Spec where
import Fhs.Util
import Fhs.StrMap
import Fhs.Types
import Fhs.Classes
import Fhs.Desugar
import Fhs.Infer

-- =========================================================================
-- First-Order Specialized IR
-- =========================================================================

type FVar = (Str, MTy)

data Atom
  = AVar FVar
  | AInt Int
  | AFloat FPWidth Int
  | ABool Bool
  | AUnit
  | AStr Str
  | AStrList MTy Str

data FExp
  = FAtom Atom
  | FCall Str [Atom]
  | FParallel ParMode Str Atom Atom [Atom]
  | FPrim Str [Atom]
  | FCon MTy Int [Atom]
  | FAlloc MTy Int [Atom]
  | FConstCell MTy Int
  | FRegion Atom FExp
  | FLet FVar FExp FExp
  | FIf Atom FExp FExp
  | FCase Atom [(Int, [FVar], FExp)] (Maybe FExp)
  | FTrap Str
  | FPanic Atom
  | FExit Atom

-- FFun name params retTy inRegion body
data FFun = FFun Str [FVar] MTy Bool FExp

ffName :: FFun -> Str
ffName (FFun n _ _ _ _) = n

ffParams :: FFun -> [FVar]
ffParams (FFun _ ps _ _ _) = ps

ffRet :: FFun -> MTy
ffRet (FFun _ _ r _ _) = r

ffInRegion :: FFun -> Bool
ffInRegion (FFun _ _ _ ir _) = ir

ffBody :: FFun -> FExp
ffBody (FFun _ _ _ _ b) = b

-- FExport cName hsFun retDesc argDescs isIO
data FExport = FExport Str Str Str [Str] Bool

-- FProg layouts funs mainName exports
data FProg = FProg [Layout] [FFun] Str [FExport]

fpLayouts :: FProg -> [Layout]
fpLayouts (FProg ls _ _ _) = ls

fpFuns :: FProg -> [FFun]
fpFuns (FProg _ fs _ _) = fs

fpMain :: FProg -> Str
fpMain (FProg _ _ m _) = m

fpExports :: FProg -> [FExport]
fpExports (FProg _ _ _ es) = es

atomMTy :: Atom -> MTy
atomMTy (AVar (_, t)) = t
atomMTy (AInt _)      = MInt
atomMTy (AFloat w _)  = MFloat w
atomMTy (ABool _)     = MBool
atomMTy AUnit         = MUnit
atomMTy (AStr _)       = MStr
atomMTy (AStrList t _) = t

-- =========================================================================
-- Compile-time Values & Closures
-- =========================================================================

data Val
  = VAtom Atom
  | VClo Clo
  | VNullCon Str [Ty]
  | VPolyLam Int SLoc [Str] Exp [Ty] [(Str, Val)]
  | VPolyRec Int SLoc [Str] [([Str], Exp)] Int [Ty] [(Str, Val)]

data Clo = Clo Head [Val]

-- LamGroup uid loc names lams
data LamGroup = LamGroup Int SLoc [Str] [Exp]

lgUid :: LamGroup -> Int
lgUid (LamGroup u _ _ _) = u

lgLoc :: LamGroup -> SLoc
lgLoc (LamGroup _ l _ _) = l

lgNames :: LamGroup -> [Str]
lgNames (LamGroup _ _ ns _) = ns

lgLams :: LamGroup -> [Exp]
lgLams (LamGroup _ _ _ ls) = ls

data Head
  = HGlobal Str [Ty]
  | HCon Str [Ty]
  | HPrim Str Ty SLoc
  | HLam LamGroup Int [Ty] [(Str, Val)]
  | HPolyRec Int SLoc [Str] [([Str], Exp)] Int [Ty] [Ty] [(Str, Val)]

-- Env vars outerTys inRegion
data Env = Env [(Str, Val)] [Ty] Bool

envVars :: Env -> [(Str, Val)]
envVars (Env vs _ _) = vs

envOuterTys :: Env -> [Ty]
envOuterTys (Env _ ts _) = ts

envInRegion :: Env -> Bool
envInRegion (Env _ _ ir) = ir

extendEnv :: Str -> Val -> Env -> Env
extendEnv x v (Env vs ts ir) = Env ((x, v) : vs) ts ir

setInRegion :: Bool -> Env -> Env
setInRegion ir (Env vs ts _) = Env vs ts ir

-- SpecState (coreProg, listFusion) layouts layoutMap dataStack memo headCounts funs nextFun nextVar nextEtaUid
data SpecState = SpecState
  (CoreProg, Bool)
  [Layout]
  (StrMap Int)
  [Str]
  Memo
  (StrMap Int)
  [FFun]
  Int
  Int
  Int

spCore :: SpecState -> CoreProg
spCore (SpecState (cp,_) _ _ _ _ _ _ _ _ _) = cp

spListFusion :: SpecState -> Bool
spListFusion (SpecState (_,enabled) _ _ _ _ _ _ _ _ _) = enabled

spTables :: SpecState -> Tables
spTables st = cpTables (spCore st)

spLayouts :: SpecState -> [Layout]
spLayouts (SpecState _ ls _ _ _ _ _ _ _ _) = ls

spLayoutMap :: SpecState -> StrMap Int
spLayoutMap (SpecState _ _ lm _ _ _ _ _ _ _) = lm

spDataStack :: SpecState -> [Str]
spDataStack (SpecState _ _ _ ds _ _ _ _ _ _) = ds

spMemo :: SpecState -> Memo
spMemo (SpecState _ _ _ _ m _ _ _ _ _) = m

spHeadCounts :: SpecState -> StrMap Int
spHeadCounts (SpecState _ _ _ _ _ hc _ _ _ _) = hc

spFuns :: SpecState -> [FFun]
spFuns (SpecState _ _ _ _ _ _ fs _ _ _) = fs

spNextFun :: SpecState -> Int
spNextFun (SpecState _ _ _ _ _ _ _ nf _ _) = nf

-- =========================================================================
-- Supported Primitives & Limits
-- =========================================================================

isSupportedPrim :: Str -> Bool
isSupportedPrim p =
  strEq p "fast.binaryRead" || strEq p "fast.binaryWrite" || strEq p "fast.binarySame" || strEq p "fast.mediaInto" || isAtomicPrim p ||
  isWidePrim p ||
  strEq p "+" || strEq p "-" || strEq p "*" || strEq p "quot" || strEq p "rem" || strEq p "neg" ||
  strEq p "==" || strEq p "/=" || strEq p "<" || strEq p "<=" || strEq p ">" || strEq p ">=" ||
  strEq p "fast.andI" || strEq p "fast.orI" || strEq p "fast.xorI" || strEq p "fast.shlI" || strEq p "fast.shrI" ||
  strEq p "fast.ashrI" || strEq p "fast.umulHigh" || strEq p "fast.uquot" || strEq p "fast.urem" ||
  strEq p "fast.ult" || strEq p "fast.ule" || strEq p "fast.ugt" || strEq p "fast.uge" ||
  strEq p "fast.intIdentity" || strEq p "fast.strIdentity" ||
  strEq p "fast.mask32" || strEq p "fast.ctpop" || strEq p "fast.cttz" || strEq p "fast.ctlz" ||
  strEq p "fast.f64.toBits" || strEq p "fast.f64.fromBits" ||
  strEq p "fast.f32.toBits" || strEq p "fast.f32.fromBits" ||
  strEq p "fast.strLen" || strEq p "fast.strAt" || strEq p "fast.strSlice" || strEq p "fast.strEq" || strEq p "fast.strCmp" ||
  strEq p "fast.strAppend" || strEq p "fast.showInt" || strEq p "fast.strAlloc" || strEq p "fast.strPoke" || strEq p "fast.strCopy" ||
  strEq p "fast.base64" || strEq p "fast.mediaKernel" || strEq p "fast.matmulF64" || strEq p "fast.schurF64" || strEq p "fast.sparseF64" || strEq p "fast.jacobiF64" || strEq p "fast.jsonColumns" ||
  strEq p "fast.sha2Str" || strEq p "fast.sha2Chunks" || strEq p "fast.sha2Bytes" ||
  strEq p "fast.strToChars" || strEq p "fast.strFromChars" ||
  strEq p "fast.listSnoc" || strEq p "fast.listReverse" || strEq p "fast.listSpan" || strEq p "fast.packedAt" ||
  strEq p "fast.reduceInt" ||
  strEq p "fast.listAppend" || strEq p "fast.listConcatN" || strEq p "fast.listConcat" || strEq p "fast.listSlice" || strEq p "fast.listAlloc" || strEq p "fast.listPoke" ||
  strEq p "fast.channelSend" || strEq p "fast.channelReceive" || strEq p "fast.channelReceived" ||
  strEq p "fast.channelBatch" || strEq p "fast.channelLane" ||
  strEq p "fast.printInt" || strEq p "fast.readInt" ||
  strEq p "fast.putStr" || strEq p "fast.putInt" || strEq p "fast.putChar" || strEq p "fast.flush" ||
  strEq p "fast.openOut" || strEq p "fast.close" || strEq p "fast.fileExists" || strEq p "fast.readFile" || strEq p "fast.fileView" || strEq p "fast.fileWindow" ||
  strEq p "fast.openMode" || strEq p "fast.hFlush" || strEq p "fast.hGetChar" || strEq p "fast.hLookAhead" ||
  strEq p "fast.hGetLine" || strEq p "fast.hGetContents" || strEq p "fast.hIsEOF" ||
  strEq p "fast.hSeek" || strEq p "fast.hTell" || strEq p "fast.hFileSize" ||
  strEq p "fast.hIsSeekable" || strEq p "fast.hIsOpen" || strEq p "fast.hIsReadable" || strEq p "fast.hIsWritable" ||
  strEq p "fast.hSetBuf" || strEq p "fast.hGetBuf" ||
  strEq p "fast.getErrno" || strEq p "fast.setErrno" ||
  strEq p "fast.ioTryEnter" || strEq p "fast.ioTryExit" || strEq p "fast.ioHasErr" || strEq p "fast.ioClearErr" ||
  strEq p "fast.ioRaise" || strEq p "fast.ioErrKind" || strEq p "fast.ioErrHandle" ||
  strEq p "fast.ioErrLoc" || strEq p "fast.ioErrMsg" || strEq p "fast.ioErrFile" || strEq p "fast.ioZero" ||
  strEq p "fast.peekI8" || strEq p "fast.peekI16" || strEq p "fast.peekI32" || strEq p "fast.peekI64" ||
  strEq p "fast.peekU8" || strEq p "fast.peekU16" || strEq p "fast.peekU32" ||
  strEq p "fast.peekF32" || strEq p "fast.peekF64" ||
  strEq p "fast.pokeI8" || strEq p "fast.pokeI16" || strEq p "fast.pokeI32" || strEq p "fast.pokeI64" ||
  strEq p "fast.pokeF32" || strEq p "fast.pokeF64" ||
  strEq p "fast.allocaBytes" || strEq p "fast.copyStrToPtr" || strEq p "fast.copyPtrToStr" || strEq p "fast.copyMem" ||
  strEq p "fast.moveMem" || strEq p "fast.fillMem" || strEq p "fast.cstrLen" ||
  strEq p "fast.hostPlatform" || strEq p "fast.argCount" || strEq p "fast.argAt" || strEq p "fast.envHas" || strEq p "fast.envGet" ||
  strEq p "fast.procReset" || strEq p "fast.procArg" || strEq p "fast.procRun" ||
  strEq p "fast.exit" || strEq p "fast.panic" ||
  strEq p "fast.withRegion" || strEq p "fast.newRef" || strEq p "fast.readRef" || strEq p "fast.writeRef" ||
  strEq p "fast.zeroVal" || strEq p "fast.refToAddr" || strEq p "fast.addrToRef" ||
  strEq p "fast.decimalBits" || (case floatPrim p of { Just _ -> True; Nothing -> False })

isAllocPrim :: Str -> Bool
isAllocPrim p =
  strEq p "fast.listSnoc" || strEq p "fast.listReverse" || strEq p "fast.listAppend" || strEq p "fast.listConcatN" || strEq p "fast.listConcat" || strEq p "fast.listAlloc" ||
  strEq p "fast.strAppend" || strEq p "fast.showInt" || strEq p "fast.strAlloc" ||
  strEq p "fast.base64" || strEq p "fast.mediaKernel" || strEq p "fast.matmulF64" || strEq p "fast.schurF64" || strEq p "fast.sparseF64" || strEq p "fast.jacobiF64" || strEq p "fast.jsonColumns" ||
  strEq p "fast.sha2Str" || strEq p "fast.sha2Chunks" || strEq p "fast.sha2Bytes" ||
  strEq p "fast.strToChars" || strEq p "fast.strFromChars" ||
  strEq p "fast.copyPtrToStr" || strEq p "fast.readFile" || strEq p "fast.fileView" || strEq p "fast.fileWindow" || strEq p "fast.hGetLine" || strEq p "fast.hGetContents" ||
  strEq p "fast.allocaBytes" ||
  strEq p "fast.atomic.new" || strEq p "fast.newRef" || strEq p "fast.f32.show" || strEq p "fast.f64.show"

maxInstancesPerHead :: Int
maxInstancesPerHead = 5000

maxTotalInstances :: Int
maxTotalInstances = 1000000

maxShapeDepth :: Int
maxShapeDepth = 30

maxDataDepth :: Int
maxDataDepth = 30

-- =========================================================================
-- Entry Point
-- =========================================================================

ffiCType :: TypeEnv -> Bool -> Ty -> Maybe Str
ffiCType te allowVoid ty =
  let -- Stop at the first recognized ABI type. Full machine unwrapping
      -- would erase the width of Int16 and turn Ptr into an integer.
      go depth t =
        case ffiKnownType allowVoid t of
          Just d -> Just d
          Nothing ->
            case t of
              TCon name args | depth < 50 ->
                case smLookup name (newtypeReps te) of
                  Just (params, rep) | length params == length args ->
                    go (depth + 1) (expandTy noLoc te (substTy (zip params args) rep))
                  _ -> Nothing
              _ -> Nothing
  in go 0 ty

ffiKnownType :: Bool -> Ty -> Maybe Str
ffiKnownType allowVoid ty =
  case ty of
    TCon nm [] ->
      if strEq nm "Int" || strEq nm "Data.Int.Int64" || strEq nm "Data.Word.Word" || strEq nm "Data.Word.Word64" ||
         strEq nm "Foreign.C.Types.CLong" || strEq nm "Foreign.C.Types.CULong" ||
         strEq nm "Foreign.C.Types.CLLong" || strEq nm "Foreign.C.Types.CULLong" ||
         strEq nm "Foreign.C.Types.CSize" || strEq nm "Foreign.C.Types.CPtrdiff" ||
         strEq nm "Foreign.C.Types.CIntPtr" || strEq nm "Foreign.C.Types.CUIntPtr" ||
         strEq nm "Foreign.C.Types.CIntMax" || strEq nm "Foreign.C.Types.CUIntMax" ||
         strEq nm "Foreign.C.Types.CTime" || strEq nm "Foreign.C.Types.CClock" ||
         strEq nm "Foreign.C.Types.CSUSeconds" ||
         strEq nm "Foreign.Ptr.IntPtr" || strEq nm "Foreign.Ptr.WordPtr" then Just "i64"
      else if strEq nm "Data.Int.Int8" || strEq nm "Foreign.C.Types.CSChar" || strEq nm "Foreign.C.Types.CChar" then Just "i8s"
      else if strEq nm "Data.Word.Word8" || strEq nm "Foreign.C.Types.CUChar" || strEq nm "Foreign.C.Types.CBool" then Just "i8u"
      else if strEq nm "Data.Int.Int16" || strEq nm "Foreign.C.Types.CShort" then Just "i16s"
      else if strEq nm "Data.Word.Word16" || strEq nm "Foreign.C.Types.CUShort" then Just "i16u"
      else if strEq nm "Data.Int.Int32" || strEq nm "Foreign.C.Types.CInt" ||
              strEq nm "Foreign.C.Types.CWchar" || strEq nm "Foreign.C.Types.CSigAtomic" then Just "i32s"
      else if strEq nm "Data.Word.Word32" || strEq nm "Foreign.C.Types.CUInt" ||
              strEq nm "Foreign.C.Types.CUSeconds" || strEq nm "Char" then Just "i32u"
      else if strEq nm "Float" || strEq nm "Foreign.C.Types.CFloat" then Just "f32"
      else if strEq nm "Double" || strEq nm "Foreign.C.Types.CDouble" then Just "f64"
      else if strEq nm "Bool" then Just "bool"
      else if strEq nm "()" && allowVoid then Just "void"
      else Nothing
    TCon nm [_] ->
      if strEq nm "Foreign.Ptr.Ptr" || strEq nm "Foreign.Ptr.FunPtr" || strEq nm "Foreign.StablePtr.StablePtr"
      then Just "ptr"
      else Nothing
    _ -> Nothing

splitFfiType :: SLoc -> TypeEnv -> Ty -> ([Str], Str, Bool)
splitFfiType loc te ty0 =
  let peel (TFun a b) acc = peel b (a : acc)
      peel r acc = (reverse acc, r)
      (args, ret0) = peel ty0 []
      (ret, isIO) =
        case ret0 of
          TCon nm [r] | strEq nm "FastPrelude.IO" -> (r, True)
          _ -> (ret0, False)
      convArg t =
        case ffiCType te False t of
          Just d  -> d
          Nothing -> dieLoc loc (strAppend "unsupported FFI argument type: " (showTy t))
      retDesc =
        case ffiCType te True ret of
          Just d  -> d
          Nothing -> dieLoc loc (strAppend "unsupported FFI return type: " (showTy ret))
  in (map convArg args, retDesc, isIO)

ffiDummyVal :: Str -> Val
ffiDummyVal d =
  if strEq d "f32" then VAtom (AFloat F32 0)
  else if strEq d "f64" then VAtom (AFloat F64 0)
  else if strEq d "bool" then VAtom (ABool False)
  else if strEq d "void" then VAtom AUnit
  else VAtom (AInt 0)

specExports :: [(SLoc, Str, Str, Ty)] -> SpecState -> ([FExport], SpecState)
specExports [] st = ([], st)
specExports ((loc, cname, qnm, ty) : rs) st =
  let tbl = spTables st
      te  = tblTypeEnv tbl
      actual = headType tbl (HGlobal qnm [])
      (argDescs, retDesc, isIO) =
        if tyEq actual ty then splitFfiType loc te ty
        else dieLoc loc (strConcat ["foreign export type mismatch for ", qnm, ": ", showTy actual, " vs ", showTy ty])
      dummyArgs = map ffiDummyVal argDescs ++ (if isIO then [VAtom AUnit] else [])
      (res, st1) = callInst False (HGlobal qnm []) dummyArgs st
      fn = case res of
             FCall f _ -> f
             _         -> dieLoc loc (strAppend "foreign export failed to specialize: " qnm)
      (rest, st2) = specExports rs st1
  in (FExport cname fn retDesc argDescs isIO : rest, st2)

fexpHasPrim :: Str -> FExp -> Bool
fexpHasPrim target e =
  case e of
    FPrim p _        -> strEq p target
    FLet _ rhs b     -> fexpHasPrim target rhs || fexpHasPrim target b
    FIf _ t f        -> fexpHasPrim target t || fexpHasPrim target f
    FCase _ alts md  -> any (\(_, _, b) -> fexpHasPrim target b) alts ||
                        (case md of { Just d -> fexpHasPrim target d; Nothing -> False })
    FRegion _ b      -> fexpHasPrim target b
    _                -> False

substFAtom :: StrMap Atom -> Atom -> Atom
substFAtom env a@(AVar (n, _)) = case smLookup n env of { Just a' -> a'; Nothing -> a }
substFAtom _   a               = a

elimIoErrExp :: StrMap Atom -> FExp -> FExp
elimIoErrExp env e =
  let sa = substFAtom env
  in case e of
       FAtom a        -> FAtom (sa a)
       FCall f as     -> FCall f (map sa as)
       FParallel m f w n as -> FParallel m f (sa w) (sa n) (map sa as)
       FPrim p as     -> if strEq p "fast.ioHasErr" then FAtom (ABool False) else FPrim p (map sa as)
       FCon t tag as  -> FCon t tag (map sa as)
       FAlloc t tag as -> FAlloc t tag (map sa as)
       FConstCell t tag -> FConstCell t tag
       FRegion cap b  -> FRegion (sa cap) (elimIoErrExp env b)
       FLet v@(vn, _) rhs b ->
         case elimIoErrExp env rhs of
           FAtom a@(ABool _) -> elimIoErrExp (smInsert vn a env) b
           rhs'              -> FLet v rhs' (elimIoErrExp env b)
       FIf c t f ->
         case sa c of
           ABool False -> elimIoErrExp env f
           ABool True  -> elimIoErrExp env t
           c'          -> FIf c' (elimIoErrExp env t) (elimIoErrExp env f)
       FCase a alts md ->
         FCase (sa a) (map (\(tg, vs, b) -> (tg, vs, elimIoErrExp env b)) alts)
                      (case md of { Just d -> Just (elimIoErrExp env d); Nothing -> Nothing })
       FTrap m  -> FTrap m
       FPanic a -> FPanic (sa a)
       FExit a  -> FExit (sa a)

fexpCalls :: FExp -> [Str] -> [Str]
fexpCalls e acc =
  case e of
    FCall f _       -> f : acc
    FParallel _ f _ _ _ -> f : acc
    FLet _ rhs b    -> fexpCalls rhs (fexpCalls b acc)
    FIf _ t f       -> fexpCalls t (fexpCalls f acc)
    FCase _ alts md ->
      let acc1 = case md of { Just d -> fexpCalls d acc; Nothing -> acc }
      in foldl (\a (_, _, b) -> fexpCalls b a) acc1 alts
    FRegion _ b     -> fexpCalls b acc
    _               -> acc

pruneReachableFuns :: Str -> [FExport] -> [FFun] -> [FFun]
pruneReachableFuns mainFn exps funs =
  let fmap0 = foldl (\m fn -> smInsert (ffName fn) fn m) smEmpty funs
      roots = mainFn : map (\(FExport _ hsFn _ _ _) -> hsFn) exps
      visit seen [] = seen
      visit seen (nm : work) =
        if smMember nm seen then visit seen work
        else
          let seen1 = smInsert nm () seen
          in case smLookup nm fmap0 of
               Just fn -> visit seen1 (fexpCalls (ffBody fn) work)
               Nothing -> visit seen1 work
      live = visit smEmpty roots
  in filter (\fn -> smMember (ffName fn) live) funs

elimDeadIoErr :: Str -> [FExport] -> [FFun] -> [FFun]
elimDeadIoErr mainFn exps funs =
  if any (\fn -> fexpHasPrim "fast.ioTryEnter" (ffBody fn)) funs then funs
  else
    let funs1 = map (\(FFun nm ps ret ir b) -> FFun nm ps ret ir (elimIoErrExp smEmpty b)) funs
    in pruneReachableFuns mainFn exps funs1

-- Recover tail edges hidden by specialized IO bind workers. Only expand
-- single-use helpers, whose fresh parameters and locals cannot collide.
-- A region, the action of a bind and other non-tail contexts stay intact.
inlineIOTails :: Memo -> [FFun] -> [FFun]
inlineIOTails (Memo buckets _) funs =
  let count m name = smInsert name (not (smMember name m)) m
      once = foldl (\m fn -> foldl count m (fexpCalls (ffBody fn) [])) smEmpty funs
      classify m (SpecKey _ _ h _, name) =
        case smLookup name once of
          Just True -> case h of
            HGlobal g _ | strEq g "FastPrelude.>>=$inst$FastPrelude.IO" ||
                          strEq g "FastPrelude.>>$inst$FastPrelude.IO" -> smInsert name True m
            HLam lg _ _ _ | null (lgNames lg) -> smInsert name False m
            _ -> m
          _ -> m
      helpers = foldl (foldl classify) smEmpty (smVals buckets)
      table = smFromList [(ffName f, f) | f <- funs, smMember (ffName f) helpers]
      rewrite fn | smMember (ffName fn) helpers = fn
      rewrite fn@(FFun name ps ret reg body) =
        let visit depth e =
              case e of
                FCall target args ->
                  if strEq target name then (depth > 0,e)
                  else case smLookup target helpers of
                    Just bind | depth < 64 && (bind || depth > 0) ->
                      case smLookup target table of
                        Just (FFun _ params _ r b) | r == reg ->
                          let (found,b1) = visit (depth+1) b
                          in if found then (True,wrapFLets (zip params (map FAtom args)) b1)
                             else (False,e)
                        _ -> (False,e)
                    _ -> (False,e)
                FLet v rhs b -> let (ok,b1) = visit depth b in (ok,FLet v rhs b1)
                FIf c t f ->
                  let (a,t1) = visit depth t
                      (b,f1) = visit depth f
                  in (a || b,FIf c t1 f1)
                FCase x alts def ->
                  let branch (tag,vs,b) = let (ok,b1) = visit depth b in (ok,(tag,vs,b1))
                      results = map branch alts
                      (ok,d) = case def of
                        Just b -> let (found,b1) = visit depth b in (found,Just b1)
                        Nothing -> (False,Nothing)
                  in (ok || any fst results,FCase x (map snd results) d)
                _ -> (False,e)
            (changed,b) = visit 0 body
        in if changed then FFun name ps ret reg b else fn
  in map rewrite funs

-- Retain the existing specialization keys just until the MIR checks.
-- Source bounds are associated by exact identity, never by guessing the
-- meaning of a (possibly colliding) sanitized LLVM symbol.
specializeProgram :: Bool -> CoreProg -> Str -> (FProg, Memo)
specializeProgram fusion cprog mainMod =
  specializeProgramEntry fusion cprog (qualName mainMod "main")

specializeProgramEntry :: Bool -> CoreProg -> Str -> (FProg, Memo)
specializeProgramEntry fusion cprog mainId =
  let st0 = SpecState (cprog,fusion) [] smEmpty [] emptyMemo smEmpty [] 0 0 (-1)
      (mainFn, st1) = specEntry mainId st0
      (exps, st2)   = specExports (tblForeignExports (cpTables cprog)) st1
      funs          = elimDeadIoErr mainFn exps (reverse (spFuns st2))
      live = pruneReachableFuns mainFn exps (inlineIOTails (spMemo st2) funs)
  in (FProg (spLayouts st2) live mainFn exps, spMemo st2)

specEntry :: Str -> SpecState -> (Str, SpecState)
specEntry mainId st =
  let tbl = spTables st
      te  = tblTypeEnv tbl
  in case lookupSig tbl mainId of
       Nothing -> die (strConcat ["entry point not defined: ", mainId])
       Just (Scheme tvs _ sigTy) ->
         if not (null tvs) || not (tyEq (unwrapRepTy te sigTy) (TFun tyWorld tyUnit))
         then die (strAppend "main must have type IO (), got: " (showTy sigTy))
         else
           let (res, st1) = callInst False (HGlobal mainId []) [VAtom AUnit] st
           in case res of
                FCall fn _ -> (fn, st1)
                _          -> die "internal error: main specialization did not produce call"

freshFVar :: Str -> MTy -> SpecState -> (FVar, SpecState)
freshFVar hint ty (SpecState cp ls lm ds memo hc fs nf nv ne) =
  ((strConcat [sanitizeId hint, "_", showInt nv], ty),
   SpecState cp ls lm ds memo hc fs nf (nv + 1) ne)

freshEtaUid :: SpecState -> (Int, SpecState)
freshEtaUid (SpecState cp ls lm ds memo hc fs nf nv ne) =
  (ne, SpecState cp ls lm ds memo hc fs nf nv (ne - 1))

-- =========================================================================
-- Monomorphic Type Representation & Layout Registration
-- =========================================================================

-- The ABI erases these newtypes to i64. Inspect their nominal types while
-- still available, including non-parametric fields of user-defined wrappers.
-- Boxed values and Ref are already rejected by isRegionFree. Explicit Int
-- casts lose provenance and therefore stay outside the --safe profile.
hasAddress :: Tables -> Ty -> Bool
hasAddress tbl ty =
  let te = tblTypeEnv tbl
      go depth t =
        if depth > maxDataDepth then True
        else case t of
          TCon name args ->
            let field c =
                  case lookupConInfo tbl c of
                    Nothing -> True
                    Just ci ->
                      let sub = zip (ciTyVars ci) args
                      in any (\f -> go (depth + 1) (substTy sub f)) (ciFields ci)
            in if elemStr name ["Foreign.Ptr.Ptr", "Foreign.Ptr.FunPtr", "Foreign.Ptr.IntPtr",
                                "Foreign.Ptr.WordPtr", "Foreign.StablePtr.StablePtr"] then True
               else case smLookup name (newtypeReps te) of
                 Just (vs, rep) -> go (depth + 1) (expandTy noLoc te (substTy (zip vs args) rep))
                 Nothing ->
                   case lookupDataInfo tbl name of
                     Just di -> not (diBoxed di) && any field (diCons di)
                     Nothing -> False
          _ -> False
  in go 0 ty

mtyOf :: SLoc -> Ty -> SpecState -> (MTy, SpecState)
mtyOf loc ty st =
  case ty of
    TCon c [] ->
      if strEq c tyConInt then (MInt, st)
      else if strEq c "AtomicWords" then (MAtomic, st)
      else if strEq c "Bits128" then (MWide, st)
      else if strEq c tyConChar then (MInt, st)
      else if strEq c "Float" then (MFloat F32, st)
      else if strEq c "Double" then (MFloat F64, st)
      else if strEq c tyConBool then (MBool, st)
      else if strEq c tyConStr then (MStr, st)
      else mtyOfData loc ty c [] st
    TCon c [et] ->
      if strEq c tyConRef then
        let (emt, st1) = mtyOf loc et st
        in if hasAddress (spTables st) et then dieLoc loc "Ref contents must be region-free"
           else (MRef emt, st1)
      else mtyOfData loc ty c [et] st
    TCon d args ->
      mtyOfData loc ty d args st
    TFun _ _ ->
      dieLoc loc (strAppend "function value escapes into first-order context: " (showTy ty))
    TApp _ _ ->
      dieLoc loc (strAppend "internal error: unreduced higher-kinded type in mtyOf: " (showTy ty))
    TVar _ ->
      dieLoc loc (strAppend "internal error: unresolved type variable in mtyOf: " (showTy ty))
    TMeta _ ->
      dieLoc loc (strAppend "internal error: unresolved meta type in mtyOf: " (showTy ty))

mtyOfData :: SLoc -> Ty -> Str -> [Ty] -> SpecState -> (MTy, SpecState)
mtyOfData loc ty d args st =
  let tbl = spTables st
      te = tblTypeEnv tbl
      unwrap depth name fields =
        case smLookup name (newtypeReps te) of
          Nothing -> TCon name fields
          Just (vs, rep) ->
            if depth > 50 then dieLoc loc (strAppend "recursive newtype: " name)
            else case expandTy loc te (substTy (zip vs fields) rep) of
                   TCon c ts -> unwrap (depth + 1) c ts
                   t -> t
  in if smMember d (newtypeReps te) then mtyOf loc (unwrap 0 d args) st
     else case lookupDataInfo tbl d of
       Nothing -> dieLoc loc (strAppend "unknown data type: " d)
       Just di ->
         let dloc = orLoc (diLoc di) loc
             cons = diCons di
         in if null cons then (MUnit, st)
            else if not (diBoxed di) && isUnitLikeData tbl cons then (MUnit, st)
            else
              let box i = if strEq d tyConList then MList i else MBox i
                  key = showTy ty
              in case smLookup key (spLayoutMap st) of
                   Just idx -> (if diBoxed di then box idx else MData idx, st)
                   Nothing ->
                     if diBoxed di then
                       if length (spDataStack st) > maxDataDepth
                       then dieLoc dloc (strAppend "unbounded recursive type instantiation: " key)
                       else
                         let SpecState cp ls lm ds memo hc fs nf nv ne = st
                             idx = length ls
                             placeholder = Layout key [] True
                             st1 = SpecState cp (snoc ls placeholder) (smInsert key idx lm) (key : ds) memo hc fs nf nv ne
                             (conLayouts, st2) = buildConLayouts dloc args cons st1
                             SpecState cp2 ls2 lm2 ds2 memo2 hc2 fs2 nf2 nv2 ne2 = st2
                             st3 = SpecState cp2 (replaceAt idx (Layout key conLayouts True) ls2) lm2 (drop 1 ds2) memo2 hc2 fs2 nf2 nv2 ne2
                         in (box idx, st3)
                     else
                       if elemStr key (spDataStack st) || length (spDataStack st) > maxDataDepth
                       then dieLoc dloc (strConcat ["recursive data type '", d, "' requires boxing"])
                       else
                         let SpecState cp ls lm ds memo hc fs nf nv ne = st
                             st1 = SpecState cp ls lm (key : ds) memo hc fs nf nv ne
                             (conLayouts, st2) = buildConLayouts dloc args cons st1
                             SpecState cp2 ls2 lm2 ds2 memo2 hc2 fs2 nf2 nv2 ne2 = st2
                             idx = length ls2
                             ly  = Layout key conLayouts False
                             st3 = SpecState cp2 (snoc ls2 ly) (smInsert key idx lm2) (drop 1 ds2) memo2 hc2 fs2 nf2 nv2 ne2
                         in (MData idx, st3)

isUnitLikeData :: Tables -> [Str] -> Bool
isUnitLikeData tbl [c] =
  case lookupConInfo tbl c of
    Just ci -> null (ciFields ci)
    Nothing -> False
isUnitLikeData _ _ = False

buildConLayouts :: SLoc -> [Ty] -> [Str] -> SpecState -> ([(Str, [MTy])], SpecState)
buildConLayouts loc dargs cs0 st0 =
  let go []     st acc = (reverse acc, st)
      go (c:cs) st acc =
        let (cl, st1) = buildConLayout loc dargs c st
        in go cs st1 (cl : acc)
  in go cs0 st0 []

buildConLayout :: SLoc -> [Ty] -> Str -> SpecState -> ((Str, [MTy]), SpecState)
buildConLayout loc dargs c st =
  let tbl = spTables st
  in case lookupConInfo tbl c of
       Nothing -> dieLoc loc (strAppend "internal error: missing constructor info: " c)
       Just ci ->
         let sub = zip (ciTyVars ci) dargs
             go []     s acc = (reverse acc, s)
             go (f:fs) s acc =
               let ft = substTy sub f
               in if isRepFunTy (tblTypeEnv tbl) ft
                  then dieLoc loc (strConcat ["function value escapes into data: constructor '", c, "' has a field of function type ", showTy ft])
                  else let (mt, s1) = mtyOf loc ft s
                       in go fs s1 (mt : acc)
             (ftys, st1) = go (ciFields ci) st []
         in ((c, ftys), st1)

-- =========================================================================
-- Head Type, Arity, Keys
-- =========================================================================

headType :: Tables -> Head -> Ty
headType tbl h =
  case h of
    HGlobal g ts ->
      case lookupSig tbl g of
        Just (Scheme tvs _ sigTy) -> substTy (zip tvs ts) sigTy
        Nothing -> die (strAppend "internal error: missing sig for " g)
    HCon c ts ->
      case lookupConInfo tbl c of
        Just ci -> constructorType (tblTypeEnv tbl) ci ts
        Nothing -> die (strAppend "internal error: missing con " c)
    HPrim _ ty _ -> ty
    HLam lg j _ _ -> eTy (nth (lgLams lg) j)
    HPolyRec _ _ _ defs j ts _ _ ->
      let (tvs, lam) = nth defs j
      in substTy (zip tvs ts) (eTy lam)

headArity :: Tables -> Head -> Int
headArity tbl h =
  let (as, _) = repArrows (tblTypeEnv tbl) (headType tbl h)
  in length as

headLoc :: Head -> SLoc
headLoc (HGlobal _ _)   = noLoc
headLoc (HCon _ _)      = noLoc
headLoc (HPrim _ _ loc) = loc
headLoc (HLam lg _ _ _) = lgLoc lg
headLoc (HPolyRec _ loc _ _ _ _ _ _) = loc

headDisplayName :: Head -> Str
headDisplayName (HGlobal g _)   = g
headDisplayName (HCon c _)      = c
headDisplayName (HPrim p _ _)   = p
headDisplayName (HLam lg j _ _) =
  if j < length (lgNames lg) then nth (lgNames lg) j
  else strAppend "lambda#" (showInt (lgUid lg))
headDisplayName (HPolyRec uid _ nms _ j _ _ _) =
  if j < length nms then nth nms j
  else strAppend "polyrec#" (showInt uid)

headIdentityKey :: Head -> Str
headIdentityKey (HGlobal g _)   = strAppend "G:" g
headIdentityKey (HCon c _)      = strAppend "C:" c
headIdentityKey (HPrim p _ _)   = strAppend "P:" p
headIdentityKey (HLam lg j _ _) = strConcat ["L:", showInt (lgUid lg), ".", showInt j]
headIdentityKey (HPolyRec uid _ _ _ j _ _ _) = strConcat ["PR:", showInt uid, ".", showInt j]

headShortName :: Head -> Str
headShortName (HGlobal g _)   = sanitizeId g
headShortName (HCon c _)      = sanitizeId c
headShortName (HPrim p _ _)   = sanitizeId p
headShortName (HLam lg j _ _) =
  if j < length (lgNames lg) then sanitizeId (nth (lgNames lg) j)
  else strAppend "lam" (sanitizeId (showInt (lgUid lg)))
headShortName (HPolyRec uid _ nms _ j _ _ _) =
  if j < length nms then sanitizeId (nth nms j)
  else strAppend "polyrec" (showInt uid)

dropRepArrows :: TypeEnv -> Int -> Ty -> Ty
dropRepArrows te n ty =
  if n <= 0 then ty
  else case unwrapRepTy te ty of
         TFun _ r -> dropRepArrows te (n - 1) r
         t        -> t

valTypeMaybe :: Tables -> Val -> Maybe Ty
valTypeMaybe tbl v =
  case v of
    VAtom (AInt _)       -> Just tyInt
    VAtom (ABool _)      -> Just tyBool
    VAtom (AStr _)       -> Just tyStr
    VAtom (AStrList _ _) -> Just (TCon tyConList [tyChar])
    VAtom AUnit          -> Just tyUnit
    VAtom (AFloat F32 _) -> Just (TCon "Float" [])
    VAtom (AFloat F64 _) -> Just (TCon "Double" [])
    VAtom (AVar _)       -> Nothing
    VClo (Clo h args)    -> Just (dropRepArrows (tblTypeEnv tbl) (length args) (headType tbl h))
    VNullCon c ts        ->
      case lookupConInfo tbl c of
        Just ci -> Just (TCon (ciType ci) ts)
        Nothing -> Nothing
    VPolyLam _ _ _ _ _ _       -> Nothing
    VPolyRec _ _ _ _ _ _ _     -> Nothing

matchRank2Ty :: TypeEnv -> Ty -> Ty -> [(Str, Ty)] -> Maybe [(Str, Ty)]
matchRank2Ty te pt vt sub =
  case pt of
    TVar v ->
      case vt of
        TVar w ->
          if strEq v w then Just sub
          else case lookupStr v sub of
                 Just prev -> if tyEq prev vt then Just sub else Nothing
                 Nothing   -> Just ((v, vt) : sub)
        _ ->
          case lookupStr v sub of
            Just prev -> if tyEq prev vt then Just sub else Nothing
            Nothing   -> Just ((v, vt) : sub)
    TFun p1 p2 ->
      case vt of
        TFun v1 v2 -> matchRank2Tys te [p1, p2] [v1, v2] sub
        _          -> matchRank2Unwrap te pt vt sub
    TCon c ps ->
      case vt of
        TCon d ts ->
          if strEq c d && length ps == length ts
          then matchRank2Tys te ps ts sub
          else matchRank2Unwrap te pt vt sub
        _ -> matchRank2Unwrap te pt vt sub
    TApp p1 p2 ->
      case splitTApp vt of
        Just (v1, v2) -> matchRank2Tys te [p1, p2] [v1, v2] sub
        Nothing       -> matchRank2Unwrap te pt vt sub
    _ -> Nothing

matchRank2Unwrap :: TypeEnv -> Ty -> Ty -> [(Str, Ty)] -> Maybe [(Str, Ty)]
matchRank2Unwrap te pt vt sub =
  let p' = unwrapRepTy te pt
      v' = unwrapRepTy te vt
  in if not (tyEq p' pt) || not (tyEq v' vt)
     then matchRank2Ty te p' v' sub
     else Nothing

matchRank2Tys :: TypeEnv -> [Ty] -> [Ty] -> [(Str, Ty)] -> Maybe [(Str, Ty)]
matchRank2Tys _  []     []     sub = Just sub
matchRank2Tys te (p:ps) (v:vs) sub =
  case matchRank2Ty te p v sub of
    Just sub1 -> matchRank2Tys te ps vs sub1
    Nothing   -> Nothing
matchRank2Tys _  _      _      _   = Nothing

inferRank2Sub :: Tables -> [Ty] -> [Val] -> [(Str, Ty)]
inferRank2Sub tbl pts vs =
  let te = tblTypeEnv tbl
      step sub (pt, v) =
        case valTypeMaybe tbl v of
          Nothing -> sub
          Just vt ->
            case matchRank2Ty te pt vt sub of
              Just sub1 -> sub1
              Nothing   -> sub
  in foldl step [] (zip pts vs)

substValTys :: [(Str, Ty)] -> Val -> Val
substValTys []  v = v
substValTys _   v@(VAtom _) = v
substValTys sub (VClo (Clo h args)) =
  VClo (Clo (substHeadTys sub h) (map (substValTys sub) args))
substValTys sub (VNullCon c ts) =
  VNullCon c (map (substTy sub) ts)
substValTys sub (VPolyLam uid lloc tvs rhs otys cap) =
  let subR = filter (\(v, _) -> not (elemStr v tvs)) sub
      rhs' = if null subR then rhs else substTysExp subR rhs
      otys' = addUniqueTys (map (substTy sub) otys) (map snd sub)
      cap' = map (\(nm, v) -> (nm, substValTys sub v)) cap
  in VPolyLam uid lloc tvs rhs' otys' cap'
substValTys sub (VPolyRec uid lloc nms defs j otys cap) =
  let defs' = map (\(tvs, e) ->
                     let subR = filter (\(v, _) -> not (elemStr v tvs)) sub
                     in (tvs, if null subR then e else substTysExp subR e)) defs
      otys' = addUniqueTys (map (substTy sub) otys) (map snd sub)
      cap' = map (\(nm, v) -> (nm, substValTys sub v)) cap
  in VPolyRec uid lloc nms defs' j otys' cap'

dataHasFunField :: Tables -> Str -> [Ty] -> Bool
dataHasFunField tbl d ts =
  case lookupDataInfo tbl d of
    Nothing -> False
    Just di ->
      let te = tblTypeEnv tbl
          conHasFun c =
            case lookupConInfo tbl c of
              Nothing -> False
              Just ci ->
                let sub = zip (ciTyVars ci) ts
                in any (\f -> isRepFunTy te (substTy sub f)) (ciFields ci)
      in any conHasFun (diCons di)

addUniqueTys :: [Ty] -> [Ty] -> [Ty]
addUniqueTys xs []     = xs
addUniqueTys xs (t:ts) =
  if any (tyEq t) xs then addUniqueTys xs ts
  else addUniqueTys (xs ++ [t]) ts

substHeadTys :: [(Str, Ty)] -> Head -> Head
substHeadTys []  h = h
substHeadTys sub h =
  case h of
    HGlobal g ts   -> HGlobal g (map (substTy sub) ts)
    HCon c ts      -> HCon c (map (substTy sub) ts)
    HPrim p ty loc -> HPrim p (substTy sub ty) loc
    HLam (LamGroup uid loc nms lams) j otys cap ->
      let lams' = map (substTysExp sub) lams
          otys' = addUniqueTys (map (substTy sub) otys) (map snd sub)
          cap'  = map (\(nm, v) -> (nm, substValTys sub v)) cap
      in HLam (LamGroup uid loc nms lams') j otys' cap'
    HPolyRec uid loc nms defs j ts otys cap ->
      let defs' = map (\(tvs, e) ->
                         let subR = filter (\(v, _) -> not (elemStr v tvs)) sub
                         in (tvs, if null subR then e else substTysExp subR e)) defs
          ts'   = map (substTy sub) ts
          otys' = addUniqueTys (map (substTy sub) otys) (map snd sub)
          cap'  = map (\(nm, v) -> (nm, substValTys sub v)) cap
      in HPolyRec uid loc nms defs' j ts' otys' cap'

lookupEnv :: SLoc -> Str -> Env -> Val
lookupEnv loc x env =
  case lookupStr x (envVars env) of
    Just v  -> v
    Nothing -> dieLoc loc (strAppend "internal error: unbound var in Spec: " x)

-- =========================================================================
-- Direct-Style Translation (ZERO Recursive CPS Closures!)
-- =========================================================================

wrapFLets :: [(FVar, FExp)] -> FExp -> FExp
wrapFLets []           body = body
wrapFLets ((v, fe):bs) body = FLet v fe (wrapFLets bs body)

flattenCApp :: Exp -> (Exp, [Exp])
flattenCApp (Exp _ _ (CApp f as)) =
  let (f0, as0) = flattenCApp f
  in (f0, as0 ++ as)
flattenCApp e = (e, [])

-- Direct calls, partial applications and higher-order arguments must all
-- use the same resolved head in the specialization cache.
globalHead :: Tables -> SLoc -> Str -> [Ty] -> Ty -> Head
globalHead tbl loc nm args ty =
  let (g, ts) = resolveMethod (tblClasses tbl) loc nm args
  in case lookupPrim tbl g of
       Just p  -> HPrim p ty loc
       Nothing -> HGlobal g ts

-- An immediately matched tuple has no first-order representation to
-- allocate. Evaluate its fields once, in constructor argument order, and
-- keep functions in the specialization environment. A use of the whole
-- tuple, or a producer with a dynamic choice, still takes the checked path.
localTuple :: Env -> Str -> Exp -> Exp -> [Val] -> SpecState -> Maybe (FExp, SpecState)
localTuple env x rhs body vs st =
  case eNode body of
    CCase (Exp _ _ (CVar y)) sc [(c,fields,b)] Nothing
      | strEq x y && getTupleArity c == Just (length fields) &&
        any (\(_,t) -> isRepFunTy (tblTypeEnv (spTables st)) t) fields &&
        countFreeVar x b == 0 && countFreeVar sc b == 0 ->
        let (source,s) = case eNode rhs of
              CGlobal g ts ->
                let s1 = ensureGlobalCore g st
                    (Scheme vars _ _,e) = getGlobalCore (spCore s1) g
                in (substTysExp (zip vars ts) e,s1)
              _ -> (rhs,st)
        in case flattenCApp source of
             (Exp _ _ (CCon con _),args) | strEq c con && length args == length fields ->
               let (vals,binds,s1) = transArgs env args s
                   env1 = Env (zip (map fst fields) vals ++ envVars env) (envOuterTys env) (envInRegion env)
                   (out,s2) = transApp env1 b vs s1
               in Just (wrapFLets binds out,s2)
             _ -> Nothing
    _ -> Nothing

transApp :: Env -> Exp -> [Val] -> SpecState -> (FExp, SpecState)
transApp env e0@(Exp ty loc node) vs st =
  let inReg = envInRegion env
      tbl   = spTables st
  in case node of
       CVar x -> applyVal inReg loc (lookupEnv loc x env) vs st
       CLocalInst x ts ->
         case lookupEnv loc x env of
           VPolyLam _ _ tvs rhs otys cap ->
             let rhs' = substTysExp (zip tvs ts) rhs
                 env' = Env cap (addUniqueTys otys ts) inReg
             in transApp env' rhs' vs st
           VPolyRec uid lloc nms defs j otys cap ->
             applyClo inReg loc (Clo (HPolyRec uid lloc nms defs j ts otys cap) []) vs st
           v -> applyVal inReg loc v vs st
       CGlobal g ts ->
         applyClo inReg loc (Clo (globalHead tbl loc g ts ty) []) vs st
       CCon c ts ->
         if strEq c "True" then
           if null vs then (FAtom (ABool True), st)
           else dieLoc loc "internal error: True applied to arguments"
         else if strEq c "False" then
           if null vs then (FAtom (ABool False), st)
           else dieLoc loc "internal error: False applied to arguments"
         else
           case lookupConInfo tbl c of
             Nothing -> dieLoc loc (strAppend "internal error: unknown constructor " c)
             Just ci ->
               if not (ciNewtype ci) && null (ciFields ci) then
                 let (mt, st1) = mtyOf loc (TCon (ciType ci) ts) st
                 in case mt of
                      MUnit ->
                        if null vs then (FAtom AUnit, st1)
                        else dieLoc loc "internal error: unit value applied to arguments"
                      _ -> applyClo inReg loc (Clo (HCon c ts) []) vs st1
               else applyClo inReg loc (Clo (HCon c ts) []) vs st
       CLit n ->
         if null vs then (FAtom (AInt n), st)
         else dieLoc loc "internal error: Int literal applied to arguments"
       CChar n ->
         if null vs then (FAtom (AInt n), st)
         else dieLoc loc "internal error: Char literal applied to arguments"
       CStr s ->
         if null vs then (FAtom (AStr s), st)
         else dieLoc loc "internal error: Str literal applied to arguments"
       CApp f args ->
         transCApp env ty loc f args vs st
       CLam _ _ ps body ->
         let n = length ps
         in if length vs < n
            then dieLoc loc "internal error: under-saturated lambda in transApp"
            else
              let (used, rest) = splitAt n vs
                  env' = Env (zip (map fst ps) used ++ envVars env) (envOuterTys env) inReg
              in transApp env' body rest st
       CLet x e b ->
         case (if envInRegion env && spListFusion st then tryInlineLinearListLet st env x e b else Nothing) of
           Just b' -> transApp env b' vs st
           Nothing ->
             case localTuple env x e b vs st of
               Just answer -> answer
               Nothing ->
                 let (v, binds, st1) = transVal env e st
                     (res, st2)      = transApp (extendEnv x v env) b vs st1
                 in (wrapFLets binds res, st2)
       CLetPoly uid x tvs e b ->
         let capVars = freeVarsExp e
             cap     = map (\v -> (v, lookupEnv loc v env)) (nubStr capVars)
             pv      = VPolyLam uid loc tvs e (envOuterTys env) cap
         in transApp (extendEnv x pv env) b vs st
       CLetRec uid binds b ->
         let names = map fst binds
             lams  = map snd binds
             _     = if all (\e -> isRepFunTy (tblTypeEnv tbl) (eTy e)) lams then ()
                     else dieLoc loc "recursive value bindings are not supported"
             lg    = LamGroup uid loc names lams
             capVars = filter (\v -> not (elemStr v names)) (concatMap freeVarsExp lams)
             cap     = map (\v -> (v, lookupEnv loc v env)) (nubStr capVars)
             recBinds = map (\(j, nm) -> (nm, VClo (Clo (HLam lg j (envOuterTys env) cap) []))) (zipIdx names)
             env' = Env (recBinds ++ envVars env) (envOuterTys env) inReg
         in transApp env' b vs st
       CLetRecPoly uid binds b ->
         let names = map (\(nm, _, _) -> nm) binds
             defs  = map (\(_, tvs, e) -> (tvs, e)) binds
             lams  = map snd defs
             _     = if all (\e -> isRepFunTy (tblTypeEnv tbl) (eTy e)) lams then ()
                     else dieLoc loc "recursive value bindings are not supported"
             capVars = filter (\v -> not (elemStr v names)) (concatMap freeVarsExp lams)
             cap     = map (\v -> (v, lookupEnv loc v env)) (nubStr capVars)
             recBinds = map (\(j, nm) -> (nm, VPolyRec uid loc names defs j (envOuterTys env) cap)) (zipIdx names)
             env' = Env (recBinds ++ envVars env) (envOuterTys env) inReg
         in transApp env' b vs st
       CIf c t e ->
         let (vc, binds, st1) = transVal env c st
         in case vc of
              VAtom ac ->
                let (ft, st2) = transApp env t vs st1
                    (fe, st3) = transApp env e vs st2
                in (wrapFLets binds (FIf ac ft fe), st3)
              _ -> dieLoc loc "internal error: function value in if condition"
       CCase scrut scrutVar alts mdef ->
         let (sv, binds, st1) = transVal env scrut st
             envS = extendEnv scrutVar sv env
             unwrapped = case alts of
                           [(c, [(field, _)], body)] -> case lookupConInfo tbl c of
                             Just ci -> if ciNewtype ci then Just (field, body) else Nothing
                             Nothing -> Nothing
                           _ -> Nothing
         in case unwrapped of
              Just (field, body) ->
                let (res, st2) = transApp (extendEnv field sv envS) body vs st1
                in (wrapFLets binds res, st2)
              Nothing ->
                if null alts then
                  let (res, st2) = case mdef of
                                     Just d  -> transApp envS d vs st1
                                     Nothing -> (FTrap "pattern match failure", st1)
                  in (wrapFLets binds res, st2)
                else case sv of
                  VNullCon conNm _ ->
                    let findAlt [] = Nothing
                        findAlt ((c, _, b) : rs) = if strEq c conNm then Just b else findAlt rs
                        (res, st2) = case findAlt alts of
                                       Just b -> transApp envS b vs st1
                                       Nothing ->
                                         case mdef of
                                           Just d  -> transApp envS d vs st1
                                           Nothing -> (FTrap "pattern match failure", st1)
                    in (wrapFLets binds res, st2)
                  VClo _ -> dieLoc loc "internal error: case on function value"
                  VAtom a ->
                    let (scMTy, st2) = mtyOf (eLoc scrut) (eTy scrut) st1
                        (res, st3) = transCaseScrut loc envS a scMTy alts mdef vs st2
                    in (wrapFLets binds res, st3)
       CTrap msg -> (FTrap msg, st)
       CAnn _ inner -> transApp env inner vs st
       CAnnPoly _ _ _ inner -> transApp env inner vs st

isNewtypeSelector :: Tables -> Str -> Bool
isNewtypeSelector tbl g =
  case smLookup g (tblFieldOwners tbl) of
    Just (_, [c]) ->
      case lookupConInfo tbl c of
        Just ci -> ciNewtype ci
        Nothing -> False
    _ -> False

isIdentityBody :: Tables -> Exp -> Bool
isIdentityBody tbl (Exp _ _ (CLam _ _ [(p, _)] body0)) =
  let strip (Exp _ _ (CAnn _ e)) = strip e
      strip e = e
      isVarOrLet target e =
        case strip e of
          Exp _ _ (CVar x) -> strEq x target
          Exp _ _ (CLet v rhs b) ->
            case strip rhs of
              Exp _ _ (CVar x) | strEq x target -> isVarOrLet v b
              _ -> False
          _ -> False
  in case strip body0 of
       Exp _ _ (CCase sc _ [(c, [(f, _)], b)] _) ->
         case strip sc of
           Exp _ _ (CVar s) | strEq s p ->
             case lookupConInfo tbl c of
               Just ci -> ciNewtype ci && isVarOrLet f b
               Nothing -> False
           _ -> False
       e -> isVarOrLet p e
isIdentityBody _ _ = False

isNewtypeUnwrapper :: SpecState -> Str -> Bool
isNewtypeUnwrapper st g =
  strEq g "FastPrelude.id" || strEq g "FastPrelude.unIO" || isNewtypeSelector (spTables st) g ||
  case smLookup g (cpGlobals (spCore st)) of
    Just (_, e) -> isIdentityBody (spTables st) e
    Nothing     -> False

maskSignedBits :: Int -> Int -> Int
maskSignedBits bits n =
  let sh = 64 - bits
  in ashrI (shlI n sh) sh

canonicalScalarNumTy :: Ty -> Ty
canonicalScalarNumTy t@(TCon nm []) =
  if strEq nm "Foreign.C.Types.CChar" || strEq nm "Foreign.C.Types.CSChar" then TCon "Data.Int.Int8" []
  else if strEq nm "Foreign.C.Types.CUChar" || strEq nm "Foreign.C.Types.CBool" then TCon "Data.Word.Word8" []
  else if strEq nm "Foreign.C.Types.CShort" then TCon "Data.Int.Int16" []
  else if strEq nm "Foreign.C.Types.CUShort" then TCon "Data.Word.Word16" []
  else if strEq nm "Foreign.C.Types.CInt" || strEq nm "Foreign.C.Types.CWchar" || strEq nm "Foreign.C.Types.CSigAtomic" then TCon "Data.Int.Int32" []
  else if strEq nm "Foreign.C.Types.CUInt" || strEq nm "Foreign.C.Types.CUSeconds" then TCon "Data.Word.Word32" []
  else if strEq nm "Foreign.C.Types.CLong" || strEq nm "Foreign.C.Types.CPtrdiff" || strEq nm "Foreign.C.Types.CLLong" ||
          strEq nm "Foreign.C.Types.CIntPtr" || strEq nm "Foreign.C.Types.CIntMax" || strEq nm "Foreign.C.Types.CClock" ||
          strEq nm "Foreign.C.Types.CTime" || strEq nm "Foreign.C.Types.CSUSeconds" || strEq nm "Foreign.Ptr.IntPtr" then TCon "Data.Int.Int64" []
  else if strEq nm "Foreign.C.Types.CULong" || strEq nm "Foreign.C.Types.CSize" || strEq nm "Foreign.C.Types.CULLong" ||
          strEq nm "Foreign.C.Types.CUIntPtr" || strEq nm "Foreign.C.Types.CUIntMax" || strEq nm "Foreign.Ptr.WordPtr" then TCon "Data.Word.Word64" []
  else if strEq nm "Foreign.C.Types.CFloat" then TCon "Float" []
  else if strEq nm "Foreign.C.Types.CDouble" then TCon "Double" []
  else t
canonicalScalarNumTy t = t

foldScalarIntLit :: Ty -> Int -> Maybe Atom
foldScalarIntLit ty0 n =
  case canonicalScalarNumTy ty0 of
    TCon nm [] ->
      if strEq nm "Int" || strEq nm "Data.Int.Int64" || strEq nm "Data.Word.Word64" || strEq nm "Data.Word.Word" then Just (AInt n)
      else if strEq nm "Data.Int.Int8"  then Just (AInt (maskSignedBits 8 n))
      else if strEq nm "Data.Int.Int16" then Just (AInt (maskSignedBits 16 n))
      else if strEq nm "Data.Int.Int32" then Just (AInt (maskSignedBits 32 n))
      else if strEq nm "Data.Word.Word8"  then Just (AInt (andI n 255))
      else if strEq nm "Data.Word.Word16" then Just (AInt (andI n 65535))
      else if strEq nm "Data.Word.Word32" then Just (AInt (andI n 4294967295))
      else if strEq nm "Double" then
        let bits = decimalBits 64 (showInt n)
        in if bits == -1 then Nothing else Just (AFloat F64 bits)
      else if strEq nm "Float" then
        let bits = decimalBits 32 (showInt n)
        in if bits == -1 then Nothing else Just (AFloat F32 bits)
      else Nothing
    _ -> Nothing

foldScalarBigIntLit :: Ty -> Str -> Maybe Atom
foldScalarBigIntLit ty0 s =
  case canonicalScalarNumTy ty0 of
    ty@(TCon nm []) ->
      if strEq nm "Double" then
        let bits = decimalBits 64 s
        in if bits == -1 then Nothing else Just (AFloat F64 bits)
      else if strEq nm "Float" then
        let bits = decimalBits 32 s
        in if bits == -1 then Nothing else Just (AFloat F32 bits)
      else foldScalarIntLit ty (parseWrapInt64 s)
    _ -> Nothing

isSignedSmallIntTy :: Ty -> Bool
isSignedSmallIntTy ty0 =
  case canonicalScalarNumTy ty0 of
    TCon nm [] ->
      strEq nm "Int" || strEq nm "Data.Int.Int8" || strEq nm "Data.Int.Int16" ||
      strEq nm "Data.Int.Int32" || strEq nm "Data.Int.Int64" ||
      strEq nm "Data.Word.Word8" || strEq nm "Data.Word.Word16" || strEq nm "Data.Word.Word32"
    _ -> False

isWideTy :: Ty -> Bool
isWideTy (TCon nm []) = strEq nm "Data.Wide.Word128" || strEq nm "Data.Wide.Int128"
isWideTy _ = False

isFixedWordOrIntTy :: Ty -> Bool
isFixedWordOrIntTy ty0 =
  let t = canonicalScalarNumTy ty0
  in case t of
       TCon nm [] -> isSignedSmallIntTy t || strEq nm "Data.Word.Word64" || strEq nm "Data.Word.Word"
       _ -> False

convertIntAtomTo :: SLoc -> Atom -> Ty -> SpecState -> Maybe (FExp, SpecState)
convertIntAtomTo _ a ty0 st =
  case canonicalScalarNumTy ty0 of
    TCon nm [] ->
      if strEq nm "Int" || strEq nm "Data.Int.Int64" || strEq nm "Data.Word.Word64" || strEq nm "Data.Word.Word" then
        Just (FAtom a, st)
      else if strEq nm "Data.Word.Word8" then
        Just (FPrim "fast.andI" [a, AInt 255], st)
      else if strEq nm "Data.Word.Word16" then
        Just (FPrim "fast.andI" [a, AInt 65535], st)
      else if strEq nm "Data.Word.Word32" then
        Just (FPrim "fast.andI" [a, AInt 4294967295], st)
      else if strEq nm "Data.Int.Int8" then
        let (v, st1) = freshFVar "se" MInt st
        in Just (FLet v (FPrim "fast.shlI" [a, AInt 56]) (FPrim "fast.ashrI" [AVar v, AInt 56]), st1)
      else if strEq nm "Data.Int.Int16" then
        let (v, st1) = freshFVar "se" MInt st
        in Just (FLet v (FPrim "fast.shlI" [a, AInt 48]) (FPrim "fast.ashrI" [AVar v, AInt 48]), st1)
      else if strEq nm "Data.Int.Int32" then
        let (v, st1) = freshFVar "se" MInt st
        in Just (FLet v (FPrim "fast.shlI" [a, AInt 32]) (FPrim "fast.ashrI" [AVar v, AInt 32]), st1)
      else if strEq nm "Double" then
        Just (FPrim "fast.f64.fromInt" [a], st)
      else if strEq nm "Float" then
        Just (FPrim "fast.f32.fromInt" [a], st)
      else Nothing
    _ -> Nothing

peelIntLitArg :: Exp -> Maybe (Either Int Str)
peelIntLitArg e0 =
  let strip (Exp _ _ (CAnn _ e)) = strip e
      strip e = e
  in case strip e0 of
       Exp _ _ (CApp (Exp _ _ (CGlobal g1 _)) [arg1]) ->
         if strEq g1 "FastPrelude.fromInt" then
           case strip arg1 of
             Exp _ _ (CLit n) -> Just (Left n)
             _ -> Nothing
         else if strEq g1 "FastPrelude.integerFromStr" then
           case strip arg1 of
             Exp _ _ (CStr s) -> Just (Right s)
             _ -> Nothing
         else if strEq g1 "FastPrelude.fromInteger" then
           peelIntLitArg arg1
         else Nothing
       _ -> Nothing

isTypeWitnessMethod :: Str -> Bool
isTypeWitnessMethod g =
  strEq g "Foreign.Storable.sizeOf" || strEq g "Foreign.Storable.alignment" ||
  strEq g "Data.Bits.bitSize" || strEq g "Data.Bits.bitSizeMaybe" || strEq g "Data.Bits.isSigned" ||
  strEq g "FastPrelude.floatRadix" || strEq g "FastPrelude.floatDigits" ||
  strEq g "FastPrelude.floatRange" || strEq g "FastPrelude.isIEEE"

isUndefinedExp :: Exp -> Bool
isUndefinedExp (Exp _ _ (CAnn _ e)) = isUndefinedExp e
isUndefinedExp (Exp _ _ (CGlobal g _)) = strEq g "FastPrelude.undefined"
isUndefinedExp _ = False

stripCAnn :: Exp -> Exp
stripCAnn (Exp _ _ (CAnn _ e)) = stripCAnn e
stripCAnn e = e

isListFirstTy :: [Ty] -> Bool
isListFirstTy (TCon c [] : _) = strEq c tyConList
isListFirstTy _               = False

isIntTy :: Ty -> Bool
isIntTy (TCon c []) = strEq c "Int"
isIntTy _           = False

isIntTyList :: [Ty] -> Bool
isIntTyList [t] = isIntTy t
isIntTyList _   = False

peelSmallListLit :: Int -> Exp -> Maybe [Exp]
peelSmallListLit lim e0 =
  let go k e acc =
        case stripCAnn e of
          Exp _ _ (CCon c _) | strEq c "[]" -> Just (reverse acc)
          Exp _ _ (CApp (Exp _ _ (CCon c _)) [hd, tl]) | strEq c ":" ->
            if k <= 0 then Nothing else go (k - 1) tl (hd : acc)
          _ -> Nothing
  in go lim e0 []

isScalarNumFusionTy :: Ty -> Bool
isScalarNumFusionTy (TCon c []) = strEq c "Int" || strEq c "Float" || strEq c "Double"
isScalarNumFusionTy _           = False

numLitExpForTy :: SLoc -> Ty -> Int -> Exp
numLitExpForTy loc ty n =
  if isIntTy ty then Exp tyInt loc (CLit n)
  else
    let fromIntE = Exp (TCon "FastPrelude.Integer" []) loc
                     (CApp (Exp (TFun tyInt (TCon "FastPrelude.Integer" [])) loc (CGlobal "FastPrelude.fromInt" []))
                           [Exp tyInt loc (CLit n)])
    in Exp ty loc (CApp (Exp (TFun (TCon "FastPrelude.Integer" []) ty) loc (CGlobal "FastPrelude.fromInteger" [ty])) [fromIntE])

isPrimScalarTy :: Ty -> Bool
isPrimScalarTy (TCon c []) = strEq c "Int" || strEq c "Char" || strEq c "Bool" || strEq c "Float" || strEq c "Double"
isPrimScalarTy _           = False

isTotalPureScalarOp :: Str -> [Ty] -> Bool
isTotalPureScalarOp g gts =
  let allPrim = all isPrimScalarTy gts
  in (allPrim &&
      (strEq g "FastPrelude.+" || strEq g "FastPrelude.-" || strEq g "FastPrelude.*" ||
       strEq g "FastPrelude.negate" || strEq g "FastPrelude.abs" || strEq g "FastPrelude.signum" ||
       strEq g "FastPrelude.==" || strEq g "FastPrelude./=" ||
       strEq g "FastPrelude.<"  || strEq g "FastPrelude.<=" ||
       strEq g "FastPrelude.>"  || strEq g "FastPrelude.>=" ||
       strEq g "FastPrelude.min" || strEq g "FastPrelude.max")) ||
     strEq g "FastPrelude.&&" || strEq g "FastPrelude.||" || strEq g "FastPrelude.not" ||
     strEq g "FastPrelude.andI" || strEq g "FastPrelude.orI" || strEq g "FastPrelude.xorI" ||
     strEq g "FastPrelude.shlI" || strEq g "FastPrelude.shrI" || strEq g "FastPrelude.ashrI" ||
     strEq g "FastPrelude.ord" || strEq g "FastPrelude.strLen"

isTrivialPureExp :: Exp -> Bool
isTrivialPureExp (Exp ty _ nd) =
  case nd of
    CVar _          -> True
    -- A scalar global or a polymorphic instantiation can run a computation.
    -- Moving a strict list binding past it can change the first trap.
    CLocalInst _ _  -> isFunTy ty
    CGlobal _ _     -> isFunTy ty
    CCon _ _        -> True
    CLit _          -> True
    CChar _         -> True
    CStr _          -> True
    CLam _ _ _ _    -> True
    CAnn _ e        -> isTrivialPureExp e
    CLet _ r b      -> isTrivialPureExp r && isTrivialPureExp b
    CIf c t e       -> isTrivialPureExp c && isTrivialPureExp t && isTrivialPureExp e
    CApp fn args    ->
      case stripCAnn fn of
        Exp _ _ (CGlobal g gts) | isTotalPureScalarOp g gts -> all isTrivialPureExp args
        Exp _ _ (CGlobal g [t]) | isIntTy t && (strEq g "FastPrelude.quot" || strEq g "FastPrelude.rem") ->
          case args of
            [a, b] ->
              case peelIntLitArg b of
                Just (Left k) -> k /= 0 && k /= -1 && isTrivialPureExp a
                _ -> False
            _ -> False
        Exp _ _ (CGlobal g gts) | strEq g "FastPrelude.fromInteger" && all isPrimScalarTy gts ->
          case args of
            [e1] ->
              case stripCAnn e1 of
                Exp _ _ (CApp (Exp _ _ (CGlobal g2 _)) [e2]) | strEq g2 "FastPrelude.fromInt" ->
                  isTrivialPureExp e2
                _ -> False
            _ -> False
        _ -> False
    _               -> False

-- A lambda is trivial to construct, but calling it is a separate question.
-- Restrict reordering to callbacks we can establish are total and pure.
totalFusionCallback :: Exp -> Bool
totalFusionCallback fn =
  case stripCAnn fn of
    Exp _ _ (CLam _ _ _ body) -> isPrimScalarTy (eTy body) && isTrivialPureExp body
    Exp _ _ (CGlobal g ts) -> isTotalPureScalarOp g ts || strEq g "FastPrelude.id"
    _ -> False

-- Resolve the actual first-order closure, including the fresh lambdas that
-- earlier fusion steps have introduced. Do not treat a function value as
-- evidence about its body. A recursive group, an unknown application or
-- exhausted analysis depth retains the materialized boundary.
fusionCallback :: SpecState -> Env -> Bool -> Exp -> Bool
fusionCallback st env allowTrap fn =
  let global g ts =
        isTotalPureScalarOp g ts || strEq g "FastPrelude.id" ||
        case lookupGlobalCore (spCore st) g of
          Just (_,e) -> totalFusionCallback e
          Nothing -> False
      value depth cap x = case lookupStr x cap of
        Just v -> closure depth v
        Nothing -> False
      closure depth v =
        if depth <= 0 then False
        else case v of
          -- Resolving a Num dictionary can turn (+) or (*) into HPrim
          -- before a subsequent map/filter layer examines this closure.
          VClo (Clo (HPrim p _ _) []) ->
            elemStr p ["+","-","*","fast.f32.add","fast.f32.sub","fast.f32.mul",
                       "fast.f64.add","fast.f64.sub","fast.f64.mul"]
          VClo (Clo (HGlobal g ts) []) -> global g ts || strEq g "FastPrelude.countListStep"
          VClo (Clo (HGlobal g _) [l,r]) | paired g ->
            closure (depth-1) l && closure (depth-1) r
          VClo (Clo (HLam lg j _ captured) []) | null (lgNames lg) ->
            callback (depth-1) captured (nth (lgLams lg) j)
          _ -> False
      paired g = elemStr g ["FastPrelude.sharedFoldStep","FastPrelude.sharedFoldRightStep"]
      without v cap = filter (\(k,_) -> not (strEq k v)) cap
      callback depth cap e =
        case stripCAnn e of
          Exp _ _ (CVar x) -> value depth cap x
          Exp _ _ (CGlobal g ts) -> global g ts || strEq g "FastPrelude.countListStep"
          Exp _ _ (CApp (Exp _ _ (CGlobal g _)) [l,r]) | paired g ->
            callback depth cap l && callback depth cap r
          Exp _ _ (CLam _ _ ps body) ->
            let scalar = case eTy body of
                  TCon "," [a,b] -> isPrimScalarTy a && isPrimScalarTy b
                  t -> isPrimScalarTy t
            in scalar && pureBody depth (foldr without cap (map fst ps)) body
          _ -> False
      pureBody depth cap e =
        case stripCAnn e of
          Exp _ _ (CApp h args) ->
            let argsOk = all (pureBody depth cap) args
            in case stripCAnn h of
                 Exp _ _ (CVar x) -> value depth cap x && argsOk
                 Exp _ _ (CGlobal g ts) ->
                   if isTotalPureScalarOp g ts then argsOk
                   else if allowTrap && (strEq g "FastPrelude.panic" ||
                           (isIntTyList ts && elemStr g ["FastPrelude.quot","FastPrelude.rem"]))
                        then argsOk
                   else isTrivialPureExp e
                 _ -> False
          Exp _ _ (CLet v rhs rest) ->
            pureBody depth cap rhs && pureBody depth (without v cap) rest
          Exp _ _ (CIf c t f) -> all (pureBody depth cap) [c,t,f]
          _ -> isTrivialPureExp e
  in callback 24 (envVars env) fn

-- A total producer alone does not suffice. A later callback can mutate
-- the input through an alias while a fused traversal still reads it.
-- An opaque producer may run in order with a total scalar consumer.
-- A read-only but partial consumer needs total producers. Reversing
-- the traversal additionally requires every producer to be total.
fusionPreservesOrder :: SpecState -> Env -> Str -> [Ty] -> [Exp] -> Bool
fusionPreservesOrder st env g ts args =
  let stages backwards op xs =
        let total = fusionCallback st env False
            compatible fs = (not backwards && total op) ||
                            (all total fs && fusionCallback st env True op)
        in case stripCAnn xs of
             Exp _ _ (CApp (Exp _ _ (CGlobal p _)) [f, _])
               | elemStr p ["FastPrelude.map", "FastPrelude.filter", "FastPrelude.concatMap",
                            "FastPrelude.takeWhile"] -> compatible [f]
             Exp _ _ (CApp (Exp _ _ (CGlobal p _)) [f, h, _])
               | elemStr p ["FastPrelude.mapFilter", "FastPrelude.filterMap"] -> compatible [f, h]
               | strEq p "FastPrelude.zipWith" || strEq p "FastPrelude.scanl" -> compatible [f]
             _ -> True
  in case args of
       [op, xs] | strEq g "FastPrelude.map" || strEq g "FastPrelude.filter" -> stages False op xs
       [op, _, xs] | isListFoldlFn g ts -> stages False op xs
       [op, _, xs] | isListFoldrFn g ts -> stages True op xs
       _ -> True

countFreeVar :: Str -> Exp -> Int
countFreeVar target (Exp _ _ nd) =
  case nd of
    CVar x -> if strEq x target then 1 else 0
    CLocalInst x _ -> if strEq x target then 1 else 0
    CApp f as -> countFreeVar target f + sum (map (countFreeVar target) as)
    CLam _ _ ps b -> if any (\(p, _) -> strEq p target) ps then 0 else countFreeVar target b
    CLet x e b -> countFreeVar target e + (if strEq x target then 0 else countFreeVar target b)
    CLetPoly _ x _ e b -> countFreeVar target e + (if strEq x target then 0 else countFreeVar target b)
    CLetRec _ bs b ->
      if any (\(n, _) -> strEq n target) bs then 0
      else sum (map (\(_, e) -> countFreeVar target e) bs) + countFreeVar target b
    CLetRecPoly _ bs b ->
      if any (\(n, _, _) -> strEq n target) bs then 0
      else sum (map (\(_, _, e) -> countFreeVar target e) bs) + countFreeVar target b
    CIf c t f -> countFreeVar target c + countFreeVar target t + countFreeVar target f
    CCase sc sv alts md ->
      let scCnt = countFreeVar target sc
          altCnt (_, fvs, b) =
            if strEq sv target || any (\(fn, _) -> strEq fn target) fvs then 0 else countFreeVar target b
          defCnt = case md of
                     Just d  -> if strEq sv target then 0 else countFreeVar target d
                     Nothing -> 0
      in scCnt + sum (map altCnt alts) + defCnt
    CAnn _ e -> countFreeVar target e
    CAnnPoly _ _ _ e -> countFreeVar target e
    _ -> 0

isListTransformerHead :: Exp -> Bool
isListTransformerHead fn =
  case stripCAnn fn of
    Exp _ _ (CGlobal g _) ->
      strEq g "FastPrelude.map" || strEq g "FastPrelude.filter" ||
      strEq g "FastPrelude.zipWith" || strEq g "FastPrelude.scanl" || strEq g "FastPrelude.takeWhile" ||
      strEq g "FastPrelude.filterMap" || strEq g "FastPrelude.mapFilter" ||
      strEq g "FastPrelude.concatMap" || strEq g "FastPrelude.reverse"
    _ -> False

isTransformedListExp :: Exp -> Bool
isTransformedListExp e =
  case stripCAnn e of
    Exp _ _ (CApp fn _) -> isListTransformerHead fn
    _                   -> False

isFusableListConsumerHead :: Bool -> Exp -> Bool
isFusableListConsumerHead allowSink fn =
  if isListTransformerHead fn then True
  else if not allowSink then False
  else
    case stripCAnn fn of
      Exp _ _ (CGlobal g gts) ->
        isListFoldlFn g gts || isListFoldrFn g gts ||
        isListLengthFn g gts ||
        strEq g "FastPrelude.sum" || strEq g "FastPrelude.listSum" ||
        strEq g "FastPrelude.product" || strEq g "FastPrelude.listProduct"
      _ -> False

substLinearListUse :: Bool -> Str -> [Str] -> Exp -> Exp -> Maybe Exp
substLinearListUse allowSink x fvE repl e0@(Exp ty loc nd) =
  case nd of
    CAnn t inner ->
      case substLinearListUse allowSink x fvE repl inner of
        Just inner' -> Just (Exp ty loc (CAnn t inner'))
        Nothing     -> Nothing
    CLet y rhs body ->
      let cRhs = countFreeVar x rhs
      in if cRhs == 1 then
           case substLinearListUse allowSink x fvE repl rhs of
             Just rhs' -> Just (Exp ty loc (CLet y rhs' body))
             Nothing   -> Nothing
         else if cRhs == 0 && isTrivialPureExp rhs && not (strEq y x) && not (elemStr y fvE) then
           case substLinearListUse allowSink x fvE repl body of
             Just body' -> Just (Exp ty loc (CLet y rhs body'))
             Nothing    -> Nothing
         else Nothing
    CApp fn args ->
      if not (isTrivialPureExp fn) || countFreeVar x fn /= 0 then Nothing
      else
        let goArgs [] _ = Nothing
            goArgs (a : rest) seen =
              let ca = countFreeVar x a
              in if ca == 0 then
                   if isTrivialPureExp a then goArgs rest (a : seen) else Nothing
                 else if ca == 1 then
                   case stripCAnn a of
                     Exp _ _ (CVar v) | strEq v x ->
                       if isFusableListConsumerHead allowSink fn
                       then Just (Exp ty loc (CApp fn (reverse seen ++ (repl : rest))))
                       else Nothing
                     _ ->
                       case substLinearListUse allowSink x fvE repl a of
                         Just a' -> Just (Exp ty loc (CApp fn (reverse seen ++ (a' : rest))))
                         Nothing -> Nothing
                 else Nothing
        in goArgs args []
    _ -> Nothing

-- Share a map only when both consumers are the built-in, total Int
-- reductions on that exact binding. Avoid moving either across any
-- intervening expression. Partial callbacks remain in original order.
sharedListPair :: Str -> Exp -> Exp -> Maybe Exp
sharedListPair x producer body =
  let onBound test e = case stripCAnn e of
        Exp t _ (CApp (Exp _ _ (CGlobal g ts)) [arg]) | isIntTy t ->
          case stripCAnn arg of
            Exp _ _ (CVar name) -> strEq name x && test g ts
            _ -> False
        _ -> False
  in case (stripCAnn producer, stripCAnn body) of
       (Exp _ _ (CApp (Exp _ _ (CGlobal mp [a,t])) [f,xs]),
        Exp result loc (CApp (Exp _ _ (CCon pair _)) [l,r]))
         | strEq mp "FastPrelude.map" && isIntTy t && strEq pair "," &&
           onBound (isListSumNumFn tyInt) l ->
             let call name = Just (Exp result loc (CApp
                   (Exp (TFun (eTy f) (TFun (eTy xs) result)) loc (CGlobal name [a])) [f,xs]))
             in if onBound (isListProductNumFn tyInt) r then call "FastPrelude.sumProductMap"
                else if onBound isListLengthFn r then call "FastPrelude.sumLengthMap"
                else Nothing
       _ -> Nothing

-- Both uses must consume the entire binding in the same direction.
-- The exact use count excludes the accumulator, callback and seed
-- capturing the shared value. Only total seeds and callback construction
-- may move ahead of the strict producer. No escaping list is duplicated.
pairedListFolds :: SpecState -> Env -> Str -> Exp -> Exp -> Maybe Exp
pairedListFolds st env x producer body =
  let direct arg = case stripCAnn arg of
        Exp _ _ (CVar y) -> strEq x y
        _ -> False
      consumer a e = case stripCAnn e of
        Exp t loc (CApp (Exp _ _ (CGlobal g ts)) [op,z,xs])
          | (isListFoldlFn g ts || isListFoldrFn g ts) && direct xs &&
            isPrimScalarTy t && isTrivialPureExp z && isTrivialPureExp op &&
            fusionCallback st env False op -> Just (isListFoldrFn g ts,op,z)
        Exp t loc (CApp (Exp _ _ (CGlobal g ts)) [xs]) | direct xs ->
          let numeric name n =
                let op = Exp (TFun t (TFun t t)) loc (CGlobal name [t])
                in Just (False,op,numLitExpForTy loc t n)
          in if isListSumNumFn t g ts then numeric "FastPrelude.+" 0
             else if isListProductNumFn t g ts then numeric "FastPrelude.*" 1
             else if isListLengthFn g ts && isIntTy t then
               Just (False,Exp (TFun t (TFun a t)) loc (CGlobal "FastPrelude.countListStep" [a]),
                     Exp tyInt loc (CLit 0))
             else Nothing
        _ -> Nothing
  in case (listElemTyFromExp producer,stripCAnn body) of
       (Just a, Exp result loc (CApp con@(Exp _ _ (CCon "," _)) [l,r])) ->
         case (consumer a l,consumer a r) of
           (Just (right,f,z),Just (other,g,w)) | right == other ->
             let stepTy = if right then TFun a (TFun result result) else TFun result (TFun a result)
                 name = if right then "FastPrelude.sharedFoldRightStep" else "FastPrelude.sharedFoldStep"
                 helper = Exp (TFun (eTy f) (TFun (eTy g) stepTy)) loc
                            (CGlobal name (if right then [a,eTy z,eTy w] else [eTy z,a,eTy w]))
                 step = Exp stepTy loc (CApp helper [f,g])
                 initial = Exp result loc (CApp con [z,w])
                 foldName = if right then "FastPrelude.listFoldr" else "FastPrelude.listFoldl"
                 foldTs = if right then [a,result] else [result,a]
                 foldFn = Exp (TFun stepTy (TFun result (TFun (eTy producer) result))) loc
                            (CGlobal foldName foldTs)
             in Just (Exp result loc (CApp foldFn [step,initial,producer]))
           _ -> Nothing
       _ -> Nothing

tryInlineLinearListLet :: SpecState -> Env -> Str -> Exp -> Exp -> Maybe Exp
tryInlineLinearListLet st env x e b =
  if isParallelProducer e then
    let isSum body =
          case stripCAnn body of
            Exp t _ (CApp (Exp _ _ (CGlobal g ts)) [arg]) ->
              case stripCAnn arg of
                Exp _ _ (CVar nm) -> strEq x nm && isIntTy t && isListSumNumFn t g ts
                _ -> elemStr g ["FastPrelude.return","FastPrelude.pure","FastPrelude.printInt"] && isSum arg
            _ -> False
    in if isSum b then substLinearListUse True x (freeVarsExp e) e b else Nothing
  else if not (isFusableListProducer e) then Nothing
  else case countFreeVar x b of
    1 -> substLinearListUse (isTransformedListExp e) x (freeVarsExp e) e b
    2 -> case sharedListPair x e b of
      Just pair -> Just pair
      Nothing -> pairedListFolds st env x e b
    _ -> Nothing

isFusableListProducer :: Exp -> Bool
isFusableListProducer e =
  case stripCAnn e of
    Exp _ _ (CApp (Exp _ _ (CGlobal g gts)) args) ->
      strEq g "FastPrelude.map" || strEq g "FastPrelude.filter" ||
      strEq g "FastPrelude.zipWith" || strEq g "FastPrelude.scanl" || strEq g "FastPrelude.takeWhile" ||
      strEq g "FastPrelude.filterMap" || strEq g "FastPrelude.mapFilter" ||
      strEq g "FastPrelude.concatMap" ||
      (strEq g "FastPrelude.reverse" && case args of { [inner] -> isFusableListProducer inner; _ -> False }) ||
      (strEq g "FastPrelude.enumFromTo" && isIntTyList gts)
    _ -> case peelSmallListLit 8 e of { Just _ -> True; Nothing -> False }

isFusableFoldInput :: Exp -> Bool
isFusableFoldInput e =
  case stripCAnn e of
    Exp _ _ (CLet _ _ body) -> isFusableFoldInput body
    _ -> isFusableListProducer e

isListFoldlFn :: Str -> [Ty] -> Bool
isListFoldlFn g gts =
  strEq g "FastPrelude.listFoldl" ||
  ((strEq g "FastPrelude.foldl" || strEq g "FastPrelude.foldl'") && isListFirstTy gts)

isListFoldrFn :: Str -> [Ty] -> Bool
isListFoldrFn g gts =
  strEq g "FastPrelude.listFoldr" ||
  ((strEq g "FastPrelude.foldr" || strEq g "FastPrelude.foldr'") && isListFirstTy gts)

isListLengthFn :: Str -> [Ty] -> Bool
isListLengthFn g gts =
  strEq g "FastPrelude.listLength" ||
  (strEq g "FastPrelude.length" && isListFirstTy gts)

isListSumNumFn :: Ty -> Str -> [Ty] -> Bool
isListSumNumFn ty g gts =
  isScalarNumFusionTy ty &&
  ((strEq g "FastPrelude.listSum" && length gts == 1 && isScalarNumFusionTy (nth gts 0)) ||
   (strEq g "FastPrelude.sum" &&
    case gts of { [t0, t1] -> isListFirstTy [t0] && isScalarNumFusionTy t1; _ -> False }))

isListProductNumFn :: Ty -> Str -> [Ty] -> Bool
isListProductNumFn ty g gts =
  isScalarNumFusionTy ty &&
  ((strEq g "FastPrelude.listProduct" && length gts == 1 && isScalarNumFusionTy (nth gts 0)) ||
   (strEq g "FastPrelude.product" &&
    case gts of { [t0, t1] -> isListFirstTy [t0] && isScalarNumFusionTy t1; _ -> False }))

listElemTyFromExp :: Exp -> Maybe Ty
listElemTyFromExp e =
  case eTy (stripCAnn e) of
    TCon c [et] | strEq c tyConList -> Just et
    _ -> Nothing

isParallelProducer :: Exp -> Bool
isParallelProducer e =
  case stripCAnn e of
    Exp _ _ (CApp (Exp _ _ (CGlobal g _)) [_, _, _]) ->
      strEq g "Control.Concurrent.parMap" || strEq g "Control.Concurrent.parGenerate"
    _ -> False

-- Match the resolved primitive and retain the original strict operand order.
-- A shared list or a floating-point fold always keeps its original semantics.
fuseParallelSum :: SLoc -> Exp -> SpecState -> Maybe (Exp, SpecState)
fuseParallelSum loc xs st =
  let make nm ts args =
        let ft = foldr TFun tyInt (map eTy args)
            fn = Exp ft loc (CGlobal (strAppend "Control.Concurrent." nm) ts)
        in Just (Exp tyInt loc (CApp fn args), st)
  in case stripCAnn xs of
       Exp _ _ (CApp (Exp _ _ (CGlobal g ts)) [w, a, b]) ->
         case (lookupPrim (spTables st) g, ts) of
           (Just p, [et, result]) | strEq p "fast.parMap" && isIntTy result ->
             case stripCAnn b of
               Exp _ _ (CApp (Exp _ _ (CGlobal en tys)) [lo, hi]) |
                 strEq en "FastPrelude.enumFromTo" && isIntTyList tys ->
                   make "parSumFromTo" [] [w, a, lo, hi]
               _ -> make "parSumMap" [et] [w, a, b]
           (Just p, [result]) | strEq p "fast.parGenerate" && isIntTy result ->
             make "parSumIndices" [] [w, a, b]
           _ -> Nothing
       _ -> Nothing

fuseListCall :: Env -> SLoc -> Ty -> Str -> [Ty] -> [Exp] -> SpecState -> Maybe (Exp, SpecState)
fuseListCall env loc ty g gts args st =
  if not (fusionPreservesOrder st env g gts args) then Nothing
  else if strEq g "FastPrelude.reverse" then
    case args of
      [xs0] ->
        case stripCAnn xs0 of
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 _)) [innerXs]) | strEq g2 "FastPrelude.reverse" ->
            Just (innerXs, st)
          _ -> Nothing
      _ -> Nothing
  else if strEq g "FastPrelude.map" then
    case (gts, args) of
      ([tyA, tyB], [fExp, xs0]) ->
        case stripCAnn xs0 of
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [tyX])) [pExp, innerXs]) | strEq g2 "FastPrelude.filter" ->
            let (uid, st1) = freshEtaUid st
                s = showInt (negate uid)
                fNm = strAppend "$fmf_" s
                pNm = strAppend "$fmp_" s
                fv  = Exp (eTy fExp) loc (CVar fNm)
                pv  = Exp (eTy pExp) loc (CVar pNm)
                fm  = Exp (TFun (TFun tyX tyBool) (TFun (TFun tyA tyB) (TFun (TCon tyConList [tyX]) ty))) loc
                          (CGlobal "FastPrelude.filterMap" [tyX, tyB])
                call = Exp ty loc (CApp fm [pv, fv, innerXs])
            in Just (Exp ty loc (CLet fNm fExp (Exp ty loc (CLet pNm pExp call))), st1)
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [tyX, _])) [gExp, innerXs]) | strEq g2 "FastPrelude.map" ->
            let (uid, st1) = freshEtaUid st
                s = showInt (negate uid)
                fNm = strAppend "$mmf_" s
                gNm = strAppend "$mmg_" s
                xNm = strAppend "$mmx_" s
                fv  = Exp (eTy fExp) loc (CVar fNm)
                gv  = Exp (eTy gExp) loc (CVar gNm)
                xv  = Exp tyX loc (CVar xNm)
                gx  = Exp tyA loc (CApp gv [xv])
                fgx = Exp tyB loc (CApp fv [gx])
                lam = Exp (TFun tyX tyB) loc (CLam loc uid [(xNm, tyX)] fgx)
                mp  = Exp (TFun (TFun tyX tyB) (TFun (TCon tyConList [tyX]) ty)) loc
                          (CGlobal "FastPrelude.map" [tyX, tyB])
                call = Exp ty loc (CApp mp [lam, innerXs])
            in Just (Exp ty loc (CLet fNm fExp (Exp ty loc (CLet gNm gExp call))), st1)
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [tyX, _])) [pExp, gExp, innerXs]) | strEq g2 "FastPrelude.filterMap" ->
            let (uid, st1) = freshEtaUid st
                s = showInt (negate uid)
                fNm = strAppend "$mfmf_" s
                pNm = strAppend "$mfmp_" s
                gNm = strAppend "$mfmg_" s
                xNm = strAppend "$mfmx_" s
                fv  = Exp (eTy fExp) loc (CVar fNm)
                pv  = Exp (eTy pExp) loc (CVar pNm)
                gv  = Exp (eTy gExp) loc (CVar gNm)
                xv  = Exp tyX loc (CVar xNm)
                gx  = Exp tyA loc (CApp gv [xv])
                fgx = Exp tyB loc (CApp fv [gx])
                lam = Exp (TFun tyX tyB) loc (CLam loc uid [(xNm, tyX)] fgx)
                fm  = Exp (TFun (TFun tyX tyBool) (TFun (TFun tyX tyB) (TFun (TCon tyConList [tyX]) ty))) loc
                          (CGlobal "FastPrelude.filterMap" [tyX, tyB])
                call = Exp ty loc (CApp fm [pv, lam, innerXs])
            in Just (Exp ty loc (CLet fNm fExp (Exp ty loc (CLet pNm pExp (Exp ty loc (CLet gNm gExp call))))), st1)
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 gts2)) [loExp, hiExp]) | strEq g2 "FastPrelude.enumFromTo" && isIntTyList gts2 ->
            let mr = Exp (TFun (TFun tyInt tyB) (TFun tyInt (TFun tyInt ty))) loc
                         (CGlobal "FastPrelude.mapRangeInt" [tyB])
            in Just (Exp ty loc (CApp mr [fExp, loExp, hiExp]), st)
          _ -> Nothing
      _ -> Nothing
  else if strEq g "FastPrelude.filter" then
    case (gts, args) of
      ([tyA], [pExp, xs0]) ->
        case stripCAnn xs0 of
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [_])) [qExp, innerXs]) | strEq g2 "FastPrelude.filter" ->
            let (uid, st1) = freshEtaUid st
                s = showInt (negate uid)
                pNm = strAppend "$ffp_" s
                qNm = strAppend "$ffq_" s
                xNm = strAppend "$ffx_" s
                pv  = Exp (eTy pExp) loc (CVar pNm)
                qv  = Exp (eTy qExp) loc (CVar qNm)
                xv  = Exp tyA loc (CVar xNm)
                qx  = Exp tyBool loc (CApp qv [xv])
                px  = Exp tyBool loc (CApp pv [xv])
                andE = Exp tyBool loc (CIf qx px (Exp tyBool loc (CCon "False" [])))
                lam = Exp (TFun tyA tyBool) loc (CLam loc uid [(xNm, tyA)] andE)
                fl  = Exp (TFun (TFun tyA tyBool) (TFun (TCon tyConList [tyA]) ty)) loc
                          (CGlobal "FastPrelude.filter" [tyA])
                call = Exp ty loc (CApp fl [lam, innerXs])
            in Just (Exp ty loc (CLet pNm pExp (Exp ty loc (CLet qNm qExp call))), st1)
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [tyX, _])) [fExp, innerXs]) | strEq g2 "FastPrelude.map" ->
            let (uid, st1) = freshEtaUid st
                s = showInt (negate uid)
                pNm = strAppend "$fmp2_" s
                fNm = strAppend "$fmf2_" s
                pv  = Exp (eTy pExp) loc (CVar pNm)
                fv  = Exp (eTy fExp) loc (CVar fNm)
                mf  = Exp (TFun (TFun tyX tyA) (TFun (TFun tyA tyBool) (TFun (TCon tyConList [tyX]) ty))) loc
                          (CGlobal "FastPrelude.mapFilter" [tyX, tyA])
                call = Exp ty loc (CApp mf [fv, pv, innerXs])
            in Just (Exp ty loc (CLet pNm pExp (Exp ty loc (CLet fNm fExp call))), st1)
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 gts2)) [loExp, hiExp]) | strEq g2 "FastPrelude.enumFromTo" && isIntTyList gts2 ->
            let fr = Exp (TFun (TFun tyInt tyBool) (TFun tyInt (TFun tyInt ty))) loc
                         (CGlobal "FastPrelude.filterRangeInt" [])
            in Just (Exp ty loc (CApp fr [pExp, loExp, hiExp]), st)
          _ | isIntTy tyA && totalFusionCallback pExp ->
              fusedLeft loc ty "FastPrelude.filterIntPacked" [] [pExp,xs0] st
          _ -> Nothing
      _ -> Nothing
  else if strEq g "FastPrelude.filterMap" then
    case (gts, args) of
      ([_, tyB], [pExp, fExp, xs0]) ->
        case stripCAnn xs0 of
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 gts2)) [loExp, hiExp]) | strEq g2 "FastPrelude.enumFromTo" && isIntTyList gts2 ->
            let fmr = Exp (TFun (TFun tyInt tyBool) (TFun (TFun tyInt tyB) (TFun tyInt (TFun tyInt ty)))) loc
                          (CGlobal "FastPrelude.filterMapRangeInt" [tyB])
            in Just (Exp ty loc (CApp fmr [pExp, fExp, loExp, hiExp]), st)
          _ -> Nothing
      _ -> Nothing
  else if strEq g "FastPrelude.mapFilter" then
    case (gts, args) of
      ([_, tyB], [fExp, pExp, xs0]) ->
        case stripCAnn xs0 of
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 gts2)) [loExp, hiExp]) | strEq g2 "FastPrelude.enumFromTo" && isIntTyList gts2 ->
            let mfr = Exp (TFun (TFun tyInt tyB) (TFun (TFun tyB tyBool) (TFun tyInt (TFun tyInt ty)))) loc
                          (CGlobal "FastPrelude.mapFilterRangeInt" [tyB])
            in Just (Exp ty loc (CApp mfr [fExp, pExp, loExp, hiExp]), st)
          _ -> Nothing
      _ -> Nothing
  else if isListSumNumFn ty g gts then
    case args of
      [xs0] | isIntTy ty && isParallelProducer xs0 -> fuseParallelSum loc xs0 st
      [xs0] | isFusableListProducer xs0 ->
        let addG = Exp (TFun ty (TFun ty ty)) loc (CGlobal "FastPrelude.+" [ty])
            zeroE = numLitExpForTy loc ty 0
            fl = Exp (TFun (TFun ty (TFun ty ty)) (TFun ty (TFun (TCon tyConList [ty]) ty))) loc
                     (CGlobal "FastPrelude.listFoldl" [ty, ty])
        in Just (Exp ty loc (CApp fl [addG, zeroE, xs0]), st)
      [xs0] | isIntTy ty -> fusedLeft loc ty "FastPrelude.packedSumInt" [] [xs0] st
      _ -> Nothing
  else if isIntTy ty && (strEq g "FastPrelude.listMinimum" ||
                         (isListFirstTy gts && strEq g "FastPrelude.minimum")) then
    case args of
      [xs0] -> fusedLeft loc ty "FastPrelude.packedMinInt" [] [xs0] st
      _ -> Nothing
  else if isIntTy ty && (strEq g "FastPrelude.listMaximum" ||
                         (isListFirstTy gts && strEq g "FastPrelude.maximum")) then
    case args of
      [xs0] -> fusedLeft loc ty "FastPrelude.packedMaxInt" [] [xs0] st
      _ -> Nothing
  else if isListProductNumFn ty g gts then
    case args of
      [xs0] | isFusableListProducer xs0 ->
        let mulG = Exp (TFun ty (TFun ty ty)) loc (CGlobal "FastPrelude.*" [ty])
            oneE = numLitExpForTy loc ty 1
            fl = Exp (TFun (TFun ty (TFun ty ty)) (TFun ty (TFun (TCon tyConList [ty]) ty))) loc
                     (CGlobal "FastPrelude.listFoldl" [ty, ty])
        in Just (Exp ty loc (CApp fl [mulG, oneE, xs0]), st)
      _ -> Nothing
  else if isListLengthFn g gts then
    case args of
      [xs0] | isFusableListProducer xs0 ->
        case stripCAnn xs0 of
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [tyX])) [innerXs]) | strEq g2 "FastPrelude.reverse" && isFusableListProducer innerXs ->
            let ll = Exp (TFun (TCon tyConList [tyX]) tyInt) loc (CGlobal "FastPrelude.listLength" [tyX])
            in Just (Exp tyInt loc (CApp ll [innerXs]), st)
          _ ->
            case listElemTyFromExp xs0 of
              Just tyX ->
                let (uid, st1) = freshEtaUid st
                    s = showInt (negate uid)
                    aNm = strAppend "$lena_" s
                    xNm = strAppend "$lenx_" s
                    av  = Exp tyInt loc (CVar aNm)
                    addG = Exp (TFun tyInt (TFun tyInt tyInt)) loc (CGlobal "FastPrelude.+" [tyInt])
                    inc = Exp tyInt loc (CApp addG [av, Exp tyInt loc (CLit 1)])
                    lam = Exp (TFun tyInt (TFun tyX tyInt)) loc (CLam loc uid [(aNm, tyInt), (xNm, tyX)] inc)
                    fl  = Exp (TFun (TFun tyInt (TFun tyX tyInt)) (TFun tyInt (TFun (TCon tyConList [tyX]) tyInt))) loc
                              (CGlobal "FastPrelude.listFoldl" [tyInt, tyX])
                in Just (Exp tyInt loc (CApp fl [lam, Exp tyInt loc (CLit 0), xs0]), st1)
              Nothing -> Nothing
      _ -> Nothing
  else if isListFoldlFn g gts then
    case args of
      [opExp, zExp, xs0] ->
        case stripCAnn xs0 of
          -- Match the strict chain before its callbacks become let-bound
          -- variables. Only the innermost producer may fail. Its evaluation
          -- order and multiplicity are unchanged, including discarded items.
          Exp _ _ (CApp (Exp _ _ (CGlobal m [a,b])) [post,
            Exp _ _ (CApp (Exp _ _ (CGlobal f [_])) [keep,
              Exp _ _ (CApp (Exp _ _ (CGlobal m0 [i,_])) [pre,
                Exp _ _ (CApp (Exp _ _ (CGlobal en ets)) [lo,hi])])])])
            | strEq m "FastPrelude.map" && strEq f "FastPrelude.filter" &&
              strEq m0 "FastPrelude.map" && strEq en "FastPrelude.enumFromTo" &&
              isIntTyList ets && isIntTy i && isIntTy a && isIntTy b && isIntTy ty &&
              totalFusionCallback opExp && totalFusionCallback post && totalFusionCallback keep ->
                fusedLeft loc ty "FastPrelude.foldlMapFilterMapRangeInt" []
                  [opExp,zExp,post,keep,pre,lo,hi] st
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [a,b,c])) [f,xs,ys]) | strEq g2 "FastPrelude.zipWith" ->
            fusedLeft loc ty "FastPrelude.foldlZipWith" [ty,c,a,b] [opExp,zExp,f,xs,ys] st
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [b,a])) [f,seed,xs]) | strEq g2 "FastPrelude.scanl" ->
            fusedLeft loc ty "FastPrelude.foldlScanl" [ty,b,a] [opExp,zExp,f,seed,xs] st
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [a])) [p,xs]) | strEq g2 "FastPrelude.takeWhile" ->
            fusedLeft loc ty "FastPrelude.foldlTakeWhile" [ty,a] [opExp,zExp,p,xs] st
          Exp _ _ (CLet vNm vRhs vBody) | isFusableFoldInput vBody ->
            let (uid, st1) = freshEtaUid st
                s = showInt (negate uid)
                opNm = strAppend "$flbo_" s
                zNm  = strAppend "$flbz_" s
                opV  = Exp (eTy opExp) loc (CVar opNm)
                zV   = Exp (eTy zExp)  loc (CVar zNm)
                fl   = Exp (TFun (eTy opExp) (TFun (eTy zExp) (TFun (eTy vBody) ty))) loc
                           (CGlobal g gts)
                call = Exp ty loc (CApp fl [opV, zV, vBody])
            in Just (Exp ty loc (CLet opNm opExp (Exp ty loc (CLet zNm zExp (Exp ty loc (CLet vNm vRhs call))))), st1)
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [tyX])) [innerXs]) | strEq g2 "FastPrelude.reverse" && isFusableListProducer innerXs ->
            let (uid, st1) = freshEtaUid st
                s = showInt (negate uid)
                opNm = strAppend "$flro_" s
                zNm  = strAppend "$flrz_" s
                xNm  = strAppend "$flrx_" s
                aNm  = strAppend "$flra_" s
                opV = Exp (eTy opExp) loc (CVar opNm)
                zV  = Exp (eTy zExp)  loc (CVar zNm)
                xv  = Exp tyX loc (CVar xNm)
                av  = Exp ty loc (CVar aNm)
                body = Exp ty loc (CApp opV [av, xv])
                lam = Exp (TFun tyX (TFun ty ty)) loc (CLam loc uid [(xNm, tyX), (aNm, ty)] body)
                fr  = Exp (TFun (TFun tyX (TFun ty ty)) (TFun ty (TFun (TCon tyConList [tyX]) ty))) loc
                          (CGlobal "FastPrelude.listFoldr" [tyX, ty])
                call = Exp ty loc (CApp fr [lam, zV, innerXs])
            in Just (Exp ty loc (CLet opNm opExp (Exp ty loc (CLet zNm zExp call))), st1)
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [tyX, tyB])) [fExp, pExp, innerXs]) | strEq g2 "FastPrelude.mapFilter" ->
            let (uid, st1) = freshEtaUid st
                s = showInt (negate uid)
                opNm = strAppend "$flmfo_" s
                zNm  = strAppend "$flmfz_" s
                fNm  = strAppend "$flmff_" s
                pNm  = strAppend "$flmfp_" s
                aNm  = strAppend "$flmfa_" s
                xNm  = strAppend "$flmfx_" s
                yNm  = strAppend "$flmfy_" s
                opV = Exp (eTy opExp) loc (CVar opNm)
                zV  = Exp (eTy zExp)  loc (CVar zNm)
                fV  = Exp (eTy fExp)  loc (CVar fNm)
                pV  = Exp (eTy pExp)  loc (CVar pNm)
                av  = Exp ty loc (CVar aNm)
                xv  = Exp tyX loc (CVar xNm)
                yv  = Exp tyB loc (CVar yNm)
                fx  = Exp tyB loc (CApp fV [xv])
                py  = Exp tyBool loc (CApp pV [yv])
                step = Exp ty loc (CApp opV [av, yv])
                body = Exp ty loc (CLet yNm fx (Exp ty loc (CIf py step av)))
                lam = Exp (TFun ty (TFun tyX ty)) loc (CLam loc uid [(aNm, ty), (xNm, tyX)] body)
                fl  = Exp (TFun (TFun ty (TFun tyX ty)) (TFun ty (TFun (TCon tyConList [tyX]) ty))) loc
                          (CGlobal "FastPrelude.listFoldl" [ty, tyX])
                call = Exp ty loc (CApp fl [lam, zV, innerXs])
            in Just (Exp ty loc (CLet opNm opExp (Exp ty loc (CLet zNm zExp (Exp ty loc (CLet fNm fExp (Exp ty loc (CLet pNm pExp call))))))), st1)
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [tyX, tyA])) [fExp, innerXs]) | strEq g2 "FastPrelude.map" ->
            let (uid, st1) = freshEtaUid st
                s = showInt (negate uid)
                opNm = strAppend "$flmo_" s
                zNm  = strAppend "$flmz_" s
                fNm  = strAppend "$flmf_" s
                aNm  = strAppend "$flma_" s
                xNm  = strAppend "$flmx_" s
                opV = Exp (eTy opExp) loc (CVar opNm)
                zV  = Exp (eTy zExp)  loc (CVar zNm)
                fV  = Exp (eTy fExp)  loc (CVar fNm)
                av  = Exp ty loc (CVar aNm)
                xv  = Exp tyX loc (CVar xNm)
                fx  = Exp tyA loc (CApp fV [xv])
                body = Exp ty loc (CApp opV [av, fx])
                lam = Exp (TFun ty (TFun tyX ty)) loc (CLam loc uid [(aNm, ty), (xNm, tyX)] body)
                fl  = Exp (TFun (TFun ty (TFun tyX ty)) (TFun ty (TFun (TCon tyConList [tyX]) ty))) loc
                          (CGlobal "FastPrelude.listFoldl" [ty, tyX])
                call = Exp ty loc (CApp fl [lam, zV, innerXs])
            in Just (Exp ty loc (CLet opNm opExp (Exp ty loc (CLet zNm zExp (Exp ty loc (CLet fNm fExp call))))), st1)
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [tyX])) [pExp, innerXs]) | strEq g2 "FastPrelude.filter" ->
            let (uid, st1) = freshEtaUid st
                s = showInt (negate uid)
                opNm = strAppend "$flfo_" s
                zNm  = strAppend "$flfz_" s
                pNm  = strAppend "$flfp_" s
                aNm  = strAppend "$flfa_" s
                xNm  = strAppend "$flfx_" s
                opV = Exp (eTy opExp) loc (CVar opNm)
                zV  = Exp (eTy zExp)  loc (CVar zNm)
                pV  = Exp (eTy pExp)  loc (CVar pNm)
                av  = Exp ty loc (CVar aNm)
                xv  = Exp tyX loc (CVar xNm)
                px  = Exp tyBool loc (CApp pV [xv])
                step = Exp ty loc (CApp opV [av, xv])
                body = Exp ty loc (CIf px step av)
                lam = Exp (TFun ty (TFun tyX ty)) loc (CLam loc uid [(aNm, ty), (xNm, tyX)] body)
                fl  = Exp (TFun (TFun ty (TFun tyX ty)) (TFun ty (TFun (TCon tyConList [tyX]) ty))) loc
                          (CGlobal "FastPrelude.listFoldl" [ty, tyX])
                call = Exp ty loc (CApp fl [lam, zV, innerXs])
            in Just (Exp ty loc (CLet opNm opExp (Exp ty loc (CLet zNm zExp (Exp ty loc (CLet pNm pExp call))))), st1)
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [tyX, tyB])) [pExp, fExp, innerXs]) | strEq g2 "FastPrelude.filterMap" ->
            let (uid, st1) = freshEtaUid st
                s = showInt (negate uid)
                opNm = strAppend "$flko_" s
                zNm  = strAppend "$flkz_" s
                pNm  = strAppend "$flkp_" s
                fNm  = strAppend "$flkf_" s
                aNm  = strAppend "$flka_" s
                xNm  = strAppend "$flkx_" s
                opV = Exp (eTy opExp) loc (CVar opNm)
                zV  = Exp (eTy zExp)  loc (CVar zNm)
                pV  = Exp (eTy pExp)  loc (CVar pNm)
                fV  = Exp (eTy fExp)  loc (CVar fNm)
                av  = Exp ty loc (CVar aNm)
                xv  = Exp tyX loc (CVar xNm)
                px  = Exp tyBool loc (CApp pV [xv])
                fx  = Exp tyB loc (CApp fV [xv])
                step = Exp ty loc (CApp opV [av, fx])
                body = Exp ty loc (CIf px step av)
                lam = Exp (TFun ty (TFun tyX ty)) loc (CLam loc uid [(aNm, ty), (xNm, tyX)] body)
                fl  = Exp (TFun (TFun ty (TFun tyX ty)) (TFun ty (TFun (TCon tyConList [tyX]) ty))) loc
                          (CGlobal "FastPrelude.listFoldl" [ty, tyX])
                call = Exp ty loc (CApp fl [lam, zV, innerXs])
            in Just (Exp ty loc (CLet opNm opExp (Exp ty loc (CLet zNm zExp (Exp ty loc (CLet pNm pExp (Exp ty loc (CLet fNm fExp call))))))), st1)
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [tyX, tyB])) [fExp, innerXs]) | strEq g2 "FastPrelude.concatMap" ->
            let (uid, st1) = freshEtaUid st
                s = showInt (negate uid)
                opNm = strAppend "$fco_" s
                zNm  = strAppend "$fcz_" s
                aNm  = strAppend "$fca_" s
                xNm  = strAppend "$fcx_" s
                opV = Exp (eTy opExp) loc (CVar opNm)
                zV  = Exp (eTy zExp)  loc (CVar zNm)
                av  = Exp ty loc (CVar aNm)
                xv  = Exp tyX loc (CVar xNm)
                inFl = Exp (TFun (TFun ty (TFun tyB ty)) (TFun ty (TFun (TCon tyConList [tyB]) ty))) loc
                           (CGlobal "FastPrelude.listFoldl" [ty, tyB])
                fl  = Exp (TFun (TFun ty (TFun tyX ty)) (TFun ty (TFun (TCon tyConList [tyX]) ty))) loc
                          (CGlobal "FastPrelude.listFoldl" [ty, tyX])
            in case stripCAnn fExp of
                 Exp _ _ (CLam _ _ [(pNm, _)] lamBody) ->
                   let body = Exp ty loc (CLet pNm xv (Exp ty loc (CApp inFl [opV, av, lamBody])))
                       lam  = Exp (TFun ty (TFun tyX ty)) loc (CLam loc uid [(aNm, ty), (xNm, tyX)] body)
                       call = Exp ty loc (CApp fl [lam, zV, innerXs])
                   in Just (Exp ty loc (CLet opNm opExp (Exp ty loc (CLet zNm zExp call))), st1)
                 _ ->
                   let fNm = strAppend "$fcf_" s
                       fV  = Exp (eTy fExp) loc (CVar fNm)
                       fx  = Exp (TCon tyConList [tyB]) loc (CApp fV [xv])
                       body = Exp ty loc (CApp inFl [opV, av, fx])
                       lam  = Exp (TFun ty (TFun tyX ty)) loc (CLam loc uid [(aNm, ty), (xNm, tyX)] body)
                       call = Exp ty loc (CApp fl [lam, zV, innerXs])
                   in Just (Exp ty loc (CLet opNm opExp (Exp ty loc (CLet zNm zExp (Exp ty loc (CLet fNm fExp call))))), st1)
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 gts2)) [loExp, hiExp]) | strEq g2 "FastPrelude.enumFromTo" && isIntTyList gts2 ->
            let rng = Exp (TFun (TFun ty (TFun tyInt ty)) (TFun ty (TFun tyInt (TFun tyInt ty)))) loc
                          (CGlobal "FastPrelude.foldlRangeInt" [ty])
            in Just (Exp ty loc (CApp rng [opExp, zExp, loExp, hiExp]), st)
          _ ->
            case peelSmallListLit 8 xs0 of
              Just elts ->
                let (uid, st1) = freshEtaUid st
                    s = showInt (negate uid)
                    opNm = strAppend "$fllo_" s
                    zNm  = strAppend "$fllz_" s
                    opV  = Exp (eTy opExp) loc (CVar opNm)
                    zV   = Exp (eTy zExp)  loc (CVar zNm)
                    mkBinds _ [] acc = (reverse acc, zV)
                    mkBinds i (e:es) acc =
                      let vNm = strConcat ["$fllv_", s, "_", showInt i]
                          vE  = Exp (eTy e) loc (CVar vNm)
                          (bs, cur) = mkBinds (i + 1) es ((vNm, e) : acc)
                      in (bs, cur)
                    (binds0, _) = mkBinds 0 elts []
                    stepFold acc (vNm, e) = Exp ty loc (CApp opV [acc, Exp (eTy e) loc (CVar vNm)])
                    folded = foldl stepFold zV binds0
                    wrapped = foldr (\(vNm, e) body -> Exp ty loc (CLet vNm e body)) folded binds0
                in Just (Exp ty loc (CLet opNm opExp (Exp ty loc (CLet zNm zExp wrapped))), st1)
              Nothing -> Nothing
      _ -> Nothing
  else if isListFoldrFn g gts then
    case args of
      [opExp, zExp, xs0] ->
        case stripCAnn xs0 of
          Exp _ _ (CLet vNm vRhs vBody) | isFusableFoldInput vBody ->
            let (uid, st1) = freshEtaUid st
                s = showInt (negate uid)
                opNm = strAppend "$frbo_" s
                zNm  = strAppend "$frbz_" s
                opV  = Exp (eTy opExp) loc (CVar opNm)
                zV   = Exp (eTy zExp)  loc (CVar zNm)
                fr   = Exp (TFun (eTy opExp) (TFun (eTy zExp) (TFun (eTy vBody) ty))) loc
                           (CGlobal g gts)
                call = Exp ty loc (CApp fr [opV, zV, vBody])
            in Just (Exp ty loc (CLet opNm opExp (Exp ty loc (CLet zNm zExp (Exp ty loc (CLet vNm vRhs call))))), st1)
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [tyX])) [innerXs]) | strEq g2 "FastPrelude.reverse" && isFusableListProducer innerXs ->
            let (uid, st1) = freshEtaUid st
                s = showInt (negate uid)
                opNm = strAppend "$frro_" s
                zNm  = strAppend "$frrz_" s
                aNm  = strAppend "$frra_" s
                xNm  = strAppend "$frrx_" s
                opV = Exp (eTy opExp) loc (CVar opNm)
                zV  = Exp (eTy zExp)  loc (CVar zNm)
                av  = Exp ty loc (CVar aNm)
                xv  = Exp tyX loc (CVar xNm)
                body = Exp ty loc (CApp opV [xv, av])
                lam = Exp (TFun ty (TFun tyX ty)) loc (CLam loc uid [(aNm, ty), (xNm, tyX)] body)
                fl  = Exp (TFun (TFun ty (TFun tyX ty)) (TFun ty (TFun (TCon tyConList [tyX]) ty))) loc
                          (CGlobal "FastPrelude.listFoldl" [ty, tyX])
                call = Exp ty loc (CApp fl [lam, zV, innerXs])
            in Just (Exp ty loc (CLet opNm opExp (Exp ty loc (CLet zNm zExp call))), st1)
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [tyX, tyB])) [fExp, pExp, innerXs]) | strEq g2 "FastPrelude.mapFilter" ->
            let (uid, st1) = freshEtaUid st
                s = showInt (negate uid)
                opNm = strAppend "$frmfo_" s
                zNm  = strAppend "$frmfz_" s
                fNm  = strAppend "$frmff_" s
                pNm  = strAppend "$frmfp_" s
                xNm  = strAppend "$frmfx_" s
                aNm  = strAppend "$frmfa_" s
                yNm  = strAppend "$frmfy_" s
                opV = Exp (eTy opExp) loc (CVar opNm)
                zV  = Exp (eTy zExp)  loc (CVar zNm)
                fV  = Exp (eTy fExp)  loc (CVar fNm)
                pV  = Exp (eTy pExp)  loc (CVar pNm)
                xv  = Exp tyX loc (CVar xNm)
                av  = Exp ty loc (CVar aNm)
                yv  = Exp tyB loc (CVar yNm)
                fx  = Exp tyB loc (CApp fV [xv])
                py  = Exp tyBool loc (CApp pV [yv])
                step = Exp ty loc (CApp opV [yv, av])
                body = Exp ty loc (CLet yNm fx (Exp ty loc (CIf py step av)))
                lam = Exp (TFun tyX (TFun ty ty)) loc (CLam loc uid [(xNm, tyX), (aNm, ty)] body)
                fr  = Exp (TFun (TFun tyX (TFun ty ty)) (TFun ty (TFun (TCon tyConList [tyX]) ty))) loc
                          (CGlobal "FastPrelude.listFoldr" [tyX, ty])
                call = Exp ty loc (CApp fr [lam, zV, innerXs])
            in Just (Exp ty loc (CLet opNm opExp (Exp ty loc (CLet zNm zExp (Exp ty loc (CLet fNm fExp (Exp ty loc (CLet pNm pExp call))))))), st1)
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [tyX, tyA])) [fExp, innerXs]) | strEq g2 "FastPrelude.map" ->
            let (uid, st1) = freshEtaUid st
                s = showInt (negate uid)
                opNm = strAppend "$frmo_" s
                zNm  = strAppend "$frmz_" s
                fNm  = strAppend "$frmf_" s
                xNm  = strAppend "$frmx_" s
                aNm  = strAppend "$frma_" s
                opV = Exp (eTy opExp) loc (CVar opNm)
                zV  = Exp (eTy zExp)  loc (CVar zNm)
                fV  = Exp (eTy fExp)  loc (CVar fNm)
                xv  = Exp tyX loc (CVar xNm)
                av  = Exp ty loc (CVar aNm)
                fx  = Exp tyA loc (CApp fV [xv])
                body = Exp ty loc (CApp opV [fx, av])
                lam = Exp (TFun tyX (TFun ty ty)) loc (CLam loc uid [(xNm, tyX), (aNm, ty)] body)
                fr  = Exp (TFun (TFun tyX (TFun ty ty)) (TFun ty (TFun (TCon tyConList [tyX]) ty))) loc
                          (CGlobal "FastPrelude.listFoldr" [tyX, ty])
                call = Exp ty loc (CApp fr [lam, zV, innerXs])
            in Just (Exp ty loc (CLet opNm opExp (Exp ty loc (CLet zNm zExp (Exp ty loc (CLet fNm fExp call))))), st1)
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [tyX])) [pExp, innerXs]) | strEq g2 "FastPrelude.filter" ->
            let (uid, st1) = freshEtaUid st
                s = showInt (negate uid)
                opNm = strAppend "$frfo_" s
                zNm  = strAppend "$frfz_" s
                pNm  = strAppend "$frfp_" s
                xNm  = strAppend "$frfx_" s
                aNm  = strAppend "$frfa_" s
                opV = Exp (eTy opExp) loc (CVar opNm)
                zV  = Exp (eTy zExp)  loc (CVar zNm)
                pV  = Exp (eTy pExp)  loc (CVar pNm)
                xv  = Exp tyX loc (CVar xNm)
                av  = Exp ty loc (CVar aNm)
                px  = Exp tyBool loc (CApp pV [xv])
                step = Exp ty loc (CApp opV [xv, av])
                body = Exp ty loc (CIf px step av)
                lam = Exp (TFun tyX (TFun ty ty)) loc (CLam loc uid [(xNm, tyX), (aNm, ty)] body)
                fr  = Exp (TFun (TFun tyX (TFun ty ty)) (TFun ty (TFun (TCon tyConList [tyX]) ty))) loc
                          (CGlobal "FastPrelude.listFoldr" [tyX, ty])
                call = Exp ty loc (CApp fr [lam, zV, innerXs])
            in Just (Exp ty loc (CLet opNm opExp (Exp ty loc (CLet zNm zExp (Exp ty loc (CLet pNm pExp call))))), st1)
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [tyX, tyB])) [pExp, fExp, innerXs]) | strEq g2 "FastPrelude.filterMap" ->
            let (uid, st1) = freshEtaUid st
                s = showInt (negate uid)
                opNm = strAppend "$frko_" s
                zNm  = strAppend "$frkz_" s
                pNm  = strAppend "$frkp_" s
                fNm  = strAppend "$frkf_" s
                xNm  = strAppend "$frkx_" s
                aNm  = strAppend "$frka_" s
                opV = Exp (eTy opExp) loc (CVar opNm)
                zV  = Exp (eTy zExp)  loc (CVar zNm)
                pV  = Exp (eTy pExp)  loc (CVar pNm)
                fV  = Exp (eTy fExp)  loc (CVar fNm)
                xv  = Exp tyX loc (CVar xNm)
                av  = Exp ty loc (CVar aNm)
                px  = Exp tyBool loc (CApp pV [xv])
                fx  = Exp tyB loc (CApp fV [xv])
                step = Exp ty loc (CApp opV [fx, av])
                body = Exp ty loc (CIf px step av)
                lam = Exp (TFun tyX (TFun ty ty)) loc (CLam loc uid [(xNm, tyX), (aNm, ty)] body)
                fr  = Exp (TFun (TFun tyX (TFun ty ty)) (TFun ty (TFun (TCon tyConList [tyX]) ty))) loc
                          (CGlobal "FastPrelude.listFoldr" [tyX, ty])
                call = Exp ty loc (CApp fr [lam, zV, innerXs])
            in Just (Exp ty loc (CLet opNm opExp (Exp ty loc (CLet zNm zExp (Exp ty loc (CLet pNm pExp (Exp ty loc (CLet fNm fExp call))))))), st1)
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 [tyX, tyB])) [fExp, innerXs]) | strEq g2 "FastPrelude.concatMap" ->
            let (uid, st1) = freshEtaUid st
                s = showInt (negate uid)
                opNm = strAppend "$frco_" s
                zNm  = strAppend "$frcz_" s
                xNm  = strAppend "$frcx_" s
                aNm  = strAppend "$frca_" s
                opV = Exp (eTy opExp) loc (CVar opNm)
                zV  = Exp (eTy zExp)  loc (CVar zNm)
                xv  = Exp tyX loc (CVar xNm)
                av  = Exp ty loc (CVar aNm)
                inFr = Exp (TFun (TFun tyB (TFun ty ty)) (TFun ty (TFun (TCon tyConList [tyB]) ty))) loc
                           (CGlobal "FastPrelude.listFoldr" [tyB, ty])
                fr  = Exp (TFun (TFun tyX (TFun ty ty)) (TFun ty (TFun (TCon tyConList [tyX]) ty))) loc
                          (CGlobal "FastPrelude.listFoldr" [tyX, ty])
            in case stripCAnn fExp of
                 Exp _ _ (CLam _ _ [(pNm, _)] lamBody) ->
                   let body = Exp ty loc (CLet pNm xv (Exp ty loc (CApp inFr [opV, av, lamBody])))
                       lam  = Exp (TFun tyX (TFun ty ty)) loc (CLam loc uid [(xNm, tyX), (aNm, ty)] body)
                       call = Exp ty loc (CApp fr [lam, zV, innerXs])
                   in Just (Exp ty loc (CLet opNm opExp (Exp ty loc (CLet zNm zExp call))), st1)
                 _ ->
                   let fNm = strAppend "$frcf_" s
                       fV  = Exp (eTy fExp) loc (CVar fNm)
                       fx  = Exp (TCon tyConList [tyB]) loc (CApp fV [xv])
                       body = Exp ty loc (CApp inFr [opV, av, fx])
                       lam  = Exp (TFun tyX (TFun ty ty)) loc (CLam loc uid [(xNm, tyX), (aNm, ty)] body)
                       call = Exp ty loc (CApp fr [lam, zV, innerXs])
                   in Just (Exp ty loc (CLet opNm opExp (Exp ty loc (CLet zNm zExp (Exp ty loc (CLet fNm fExp call))))), st1)
          Exp _ _ (CApp (Exp _ _ (CGlobal g2 gts2)) [loExp, hiExp]) | strEq g2 "FastPrelude.enumFromTo" && isIntTyList gts2 ->
            let rng = Exp (TFun (TFun tyInt (TFun ty ty)) (TFun ty (TFun tyInt (TFun tyInt ty)))) loc
                          (CGlobal "FastPrelude.foldrRangeInt" [ty])
            in Just (Exp ty loc (CApp rng [opExp, zExp, loExp, hiExp]), st)
          _ ->
            case peelSmallListLit 8 xs0 of
              Just elts ->
                let (uid, st1) = freshEtaUid st
                    s = showInt (negate uid)
                    opNm = strAppend "$frlo_" s
                    zNm  = strAppend "$frlz_" s
                    opV  = Exp (eTy opExp) loc (CVar opNm)
                    zV   = Exp (eTy zExp)  loc (CVar zNm)
                    mkBinds _ [] acc = reverse acc
                    mkBinds i (e:es) acc =
                      let vNm = strConcat ["$frlv_", s, "_", showInt i]
                      in mkBinds (i + 1) es ((vNm, e) : acc)
                    binds0 = mkBinds 0 elts []
                    stepFold (vNm, e) acc = Exp ty loc (CApp opV [Exp (eTy e) loc (CVar vNm), acc])
                    folded = foldr stepFold zV binds0
                    wrapped = foldr (\(vNm, e) body -> Exp ty loc (CLet vNm e body)) folded binds0
                in Just (Exp ty loc (CLet opNm opExp (Exp ty loc (CLet zNm zExp wrapped))), st1)
              Nothing -> Nothing
      _ -> Nothing
  else Nothing

fusedLeft :: SLoc -> Ty -> Str -> [Ty] -> [Exp] -> SpecState -> Maybe (Exp, SpecState)
fusedLeft loc ty name tys args st =
  let ft = foldr TFun ty (map eTy args)
  in Just (Exp ty loc (CApp (Exp ft loc (CGlobal name tys)) args), st)

transCApp :: Env -> Ty -> SLoc -> Exp -> [Exp] -> [Val] -> SpecState -> (FExp, SpecState)
transCApp env ty loc f args vs st =
  case eNode f of
    CGlobal g gts ->
      case (if null vs && spListFusion st then fuseListCall env loc ty g gts args st else Nothing) of
        Just (fused, stF) -> transApp env fused vs stF
        Nothing -> transCAppGlobal env ty loc f g gts args vs st
    CCon c _ ->
      case lookupConInfo (spTables st) c of
        Just ci | ciNewtype ci ->
          case args of
            (e1 : restArgs) ->
              let (avs, binds, st1) = transArgs env restArgs st
                  allRest = avs ++ vs
                  (e1', env') =
                    if null (ciRank2Vars ci) then (e1, env)
                    else
                      let tbl = spTables st1
                          (pTys, _) = repArrows (tblTypeEnv tbl) (eTy e1)
                          rkSub = inferRank2Sub tbl pTys allRest
                      in if null rkSub then (e1, env)
                         else (substTysExp rkSub e1,
                               Env (map (\(nm, v) -> (nm, substValTys rkSub v)) (envVars env))
                                   (addUniqueTys (map (substTy rkSub) (envOuterTys env)) (map snd rkSub))
                                   (envInRegion env))
                  (res, st2) = transApp env' e1' allRest st1
              in (wrapFLets binds res, st2)
            [] ->
              let (avs, binds, st1) = transArgs env args st
                  (res, st2)        = transApp env f (avs ++ vs) st1
              in (wrapFLets binds res, st2)
        _ ->
          let (avs, binds, st1) = transArgs env args st
              (res, st2)        = transApp env f (avs ++ vs) st1
          in (wrapFLets binds res, st2)
    _ ->
      let (avs, binds, st1) = transArgs env args st
          (res, st2)        = transApp env f (avs ++ vs) st1
      in (wrapFLets binds res, st2)

transCAppGlobal :: Env -> Ty -> SLoc -> Exp -> Str -> [Ty] -> [Exp] -> [Val] -> SpecState -> (FExp, SpecState)
transCAppGlobal env ty loc f g gts args vs st =
      if isTypeWitnessMethod g && null vs then
        case args of
          [arg] | isUndefinedExp arg ->
            let (mt, st1) = mtyOf loc (eTy arg) st
                (v, st2)  = freshFVar "wit" mt st1
                (res, st3) = transApp env f [VAtom (AVar v)] st2
            in (FLet v (FPrim "fast.zeroVal" [AUnit]) res, st3)
          _ ->
            let (avs, binds, st1) = transArgs env args st
                (res, st2)        = transApp env f (avs ++ vs) st1
            in (wrapFLets binds res, st2)
      else if strEq g "FastPrelude.fromInteger" && null vs then
        case (gts, args) of
          -- Only the installed Size and a direct nonnegative Int literal
          -- have this representation. Never narrow a big Integer via the
          -- wrapping scalar path. Dynamic inputs still call Size.checked.
          ([TCon "Data.Sized.Size" []],
           [Exp _ _ (CApp (Exp _ _ (CGlobal "FastPrelude.fromInt" [])) [Exp _ _ (CLit n)])])
            | n >= 0 -> (FAtom (AInt n), st)
          ([dstTy], [arg]) ->
            case peelIntLitArg arg of
              Just (Left n) | isWideTy dstTy -> (FPrim "fast.wide.sext" [AInt n], st)
              Just (Right s) | isWideTy dstTy ->
                let (h,l) = parseWrapInt128 s
                in (FPrim "fast.wide.pack" [AInt h, AInt l], st)
              Just (Left n) ->
                case foldScalarIntLit dstTy n of
                  Just atom -> (FAtom atom, st)
                  Nothing ->
                    case dstTy of
                      TCon nm [] | strEq nm "FastPrelude.Integer" -> transApp env arg [] st
                      _ ->
                        let (avs, binds, st1) = transArgs env args st
                            (res, st2)        = transApp env f (avs ++ vs) st1
                        in (wrapFLets binds res, st2)
              Just (Right s) ->
                case foldScalarBigIntLit dstTy s of
                  Just atom -> (FAtom atom, st)
                  Nothing ->
                    case dstTy of
                      TCon nm [] | strEq nm "FastPrelude.Integer" -> transApp env arg [] st
                      _ ->
                        let (avs, binds, st1) = transArgs env args st
                            (res, st2)        = transApp env f (avs ++ vs) st1
                        in (wrapFLets binds res, st2)
              Nothing ->
                let (avs, binds, st1) = transArgs env args st
                    (res, st2)        = transApp env f (avs ++ vs) st1
                in (wrapFLets binds res, st2)
          _ ->
            let (avs, binds, st1) = transArgs env args st
                (res, st2)        = transApp env f (avs ++ vs) st1
            in (wrapFLets binds res, st2)
      else if strEq g "FastPrelude.fromIntegral" && null vs then
        case (gts, args) of
          ([srcTy, dstTy], [arg]) | isWideTy dstTy && (isWideTy srcTy || isFixedWordOrIntTy srcTy) ->
            let (v, binds, st1) = transVal env arg st
                a = expectAtom loc "wide conversion" v
                op = if isSignedSmallIntTy srcTy then "fast.wide.sext" else "fast.wide.zext"
            in (wrapFLets binds (if isWideTy srcTy then FAtom a else FPrim op [a]), st1)
          ([srcTy, dstTy], [arg]) | isWideTy srcTy && isFixedWordOrIntTy dstTy ->
            let (v, binds, st1) = transVal env arg st
                a = expectAtom loc "wide conversion" v
                (lo, st2) = freshFVar "low" MInt st1
            in case convertIntAtomTo loc (AVar lo) dstTy st2 of
                 Just (res, st3) -> (wrapFLets binds (FLet lo (FPrim "fast.wide.lo" [a]) res), st3)
                 Nothing -> dieLoc loc "unsupported wide conversion"
          ([srcTy, dstTy], [arg]) | isSignedSmallIntTy srcTy || (isFixedWordOrIntTy srcTy && isFixedWordOrIntTy dstTy) ->
            let (v, binds, st1) = transVal env arg st
                a = expectAtom loc "fromIntegral argument must be scalar" v
            in case convertIntAtomTo loc a dstTy st1 of
                 Just (res, st2) -> (wrapFLets binds res, st2)
                 Nothing ->
                   let (res, st2) = transApp env f [v] st1
                   in (wrapFLets binds res, st2)
          _ ->
            let (avs, binds, st1) = transArgs env args st
                (res, st2)        = transApp env f (avs ++ vs) st1
            in (wrapFLets binds res, st2)
      else if strEq g "FastPrelude.toInt" && null vs then
        case (gts, args) of
          ([srcTy], [arg]) | isWideTy srcTy ->
            let (v, binds, st1) = transVal env arg st
            in (wrapFLets binds (FPrim "fast.wide.lo" [expectAtom loc "toInt" v]), st1)
          ([srcTy], [arg]) | isFixedWordOrIntTy srcTy -> transApp env arg [] st
          _ ->
            let (avs, binds, st1) = transArgs env args st
                (res, st2)        = transApp env f (avs ++ vs) st1
            in (wrapFLets binds res, st2)
      else if strEq g "FastPrelude.realToFrac" && null vs then
        case (gts, args) of
          ([srcTy0, dstTy0], [arg]) ->
            case (canonicalScalarNumTy srcTy0, canonicalScalarNumTy dstTy0) of
              (srcTy@(TCon sNm []), TCon dNm []) ->
                if strEq sNm dNm && (strEq sNm "Double" || strEq sNm "Float") then
                  transApp env arg [] st
                else if strEq sNm "Float" && strEq dNm "Double" then
                  let (v, binds, st1) = transVal env arg st
                  in (wrapFLets binds (FPrim "fast.f64.convert" [expectAtom loc "realToFrac" v]), st1)
                else if strEq sNm "Double" && strEq dNm "Float" then
                  let (v, binds, st1) = transVal env arg st
                  in (wrapFLets binds (FPrim "fast.f32.convert" [expectAtom loc "realToFrac" v]), st1)
                else if isSignedSmallIntTy srcTy && (strEq dNm "Double" || strEq dNm "Float") then
                  let (v, binds, st1) = transVal env arg st
                      p = if strEq dNm "Double" then "fast.f64.fromInt" else "fast.f32.fromInt"
                  in (wrapFLets binds (FPrim p [expectAtom loc "realToFrac" v]), st1)
                else
                  let (avs, binds, st1) = transArgs env args st
                      (res, st2)        = transApp env f (avs ++ vs) st1
                  in (wrapFLets binds res, st2)
              _ ->
                let (avs, binds, st1) = transArgs env args st
                    (res, st2)        = transApp env f (avs ++ vs) st1
                in (wrapFLets binds res, st2)
          _ ->
            let (avs, binds, st1) = transArgs env args st
                (res, st2)        = transApp env f (avs ++ vs) st1
            in (wrapFLets binds res, st2)
      else if strEq g "FastPrelude.$" then
        case args of
          (f1 : restArgs) ->
            let (f0, as0) = flattenCApp f1
            in transApp env (Exp ty loc (CApp f0 (as0 ++ restArgs))) vs st
          [] ->
            let (avs, binds, st1) = transArgs env args st
                (res, st2)        = transApp env f (avs ++ vs) st1
            in (wrapFLets binds res, st2)
      else if isNewtypeUnwrapper st g then
        case args of
          (e1 : restArgs) ->
            let (avs, binds, st1) = transArgs env restArgs st
                (res, st2)        = transApp env e1 (avs ++ vs) st1
            in (wrapFLets binds res, st2)
          [] ->
            let (avs, binds, st1) = transArgs env args st
                (res, st2)        = transApp env f (avs ++ vs) st1
            in (wrapFLets binds res, st2)
      else if strEq g "FastPrelude.withRegion" then
        case args of
          [capExp, actExp] ->
            case vs of
              [wVal] ->
                let te = tblTypeEnv (spTables st)
                    retTy = case unwrapRepTy te ty of { TFun _ r -> r; _ -> ty }
                    (retMTy, st1) = mtyOf loc retTy st
                in if not (isRegionFree (spLayouts st1) retMTy) || hasAddress (spTables st) retTy
                   then dieLoc loc (strConcat ["value of type ", showTy retTy, " escapes region"])
                   else
                     let (capV, binds, st2) = transVal env capExp st1
                         capA = expectAtom loc "withRegion capacity must be an Int" capV
                         (body, st3) = transApp (setInRegion True env) actExp [wVal] st2
                     in (wrapFLets binds (FRegion capA body), st3)
              (_ : _ : _) -> dieLoc loc "function value escapes region"
              []          -> dieLoc loc "internal error: withRegion missing world argument"
          _ ->
            let (avs, binds, st1) = transArgs env args st
                (res, st2)        = transApp env f (avs ++ vs) st1
            in (wrapFLets binds res, st2)
      else if null vs && strEq g "FastPrelude.&&" then
        case args of
          [a, b] ->
            let (va, binds, st1) = transVal env a st
            in case va of
                 VAtom atomA ->
                   let (fb, st2) = transApp env b [] st1
                   in (wrapFLets binds (FIf atomA fb (FAtom (ABool False))), st2)
                 _ -> dieLoc loc "internal error: non-bool in &&"
          _ ->
            let (avs, binds, st1) = transArgs env args st
                (res, st2)        = transApp env f (avs ++ vs) st1
            in (wrapFLets binds res, st2)
      else if null vs && strEq g "FastPrelude.||" then
        case args of
          [a, b] ->
            let (va, binds, st1) = transVal env a st
            in case va of
                 VAtom atomA ->
                   let (fb, st2) = transApp env b [] st1
                   in (wrapFLets binds (FIf atomA (FAtom (ABool True)) fb), st2)
                 _ -> dieLoc loc "internal error: non-bool in ||"
          _ ->
            let (avs, binds, st1) = transArgs env args st
                (res, st2)        = transApp env f (avs ++ vs) st1
            in (wrapFLets binds res, st2)
      else if null vs && (strEq g "FastPrelude.++" || strEq g "FastPrelude.primListAppend") then
        let flattenApp e@(Exp _ _ nd) =
              case nd of
                CAnn _ inner -> flattenApp inner
                CApp f0 [x, y] ->
                  case eNode f0 of
                    CGlobal g0 _ | strEq g0 "FastPrelude.++" || strEq g0 "FastPrelude.primListAppend" ->
                      flattenApp x ++ flattenApp y
                    _ -> [e]
                _ -> [e]
        in case args of
             [a, b] ->
               let parts = flattenApp a ++ flattenApp b
               in if length parts >= 3 then
                    if not (envInRegion env)
                    then dieLoc loc "allocation outside of any region (wrap the computation in withRegion)"
                    else
                      let (pvs, binds, st1) = transArgs env parts st
                          atoms = map (expectAtom loc "function value in list concat") pvs
                      in (wrapFLets binds (FPrim "fast.listConcatN" atoms), st1)
                  else
                    let (avs, binds, st1) = transArgs env args st
                        (res, st2)        = transApp env f (avs ++ vs) st1
                    in (wrapFLets binds res, st2)
             _ ->
               let (avs, binds, st1) = transArgs env args st
                   (res, st2)        = transApp env f (avs ++ vs) st1
               in (wrapFLets binds res, st2)
      else
        let (avs, binds, st1) = transArgs env args st
            (res, st2)        = transApp env f (avs ++ vs) st1
        in (wrapFLets binds res, st2)

transCaseScrut :: SLoc -> Env -> Atom -> MTy -> [(Str, [(Str, Ty)], Exp)] -> Maybe Exp -> [Val] -> SpecState -> (FExp, SpecState)
transCaseScrut loc envS a scMTy alts mdef vs st =
  case scMTy of
    MBool ->
      let mTrue  = lookupStr "True"  (map (\(c, _, b) -> (c, b)) alts)
          mFalse = lookupStr "False" (map (\(c, _, b) -> (c, b)) alts)
          runBranch mb s =
            case mb of
              Just b  -> transApp envS b vs s
              Nothing ->
                case mdef of
                  Just d  -> transApp envS d vs s
                  Nothing -> (FTrap "pattern match failure", s)
          (ft, st1) = runBranch mTrue st
          (ff, st2) = runBranch mFalse st1
      in (FIf a ft ff, st2)
    MUnit ->
      case alts of
        ((_, _, b) : _) -> transApp envS b vs st
        [] ->
          case mdef of
            Just d  -> transApp envS d vs st
            Nothing -> (FTrap "pattern match failure", st)
    MData layIdx -> transDataCase envS a layIdx alts mdef vs st
    MList layIdx -> transDataCase envS a layIdx alts mdef vs st
    MBox  layIdx -> transDataCase envS a layIdx alts mdef vs st
    _ -> dieLoc loc (strAppend "internal error: direct case on non-ADT type " (showMTy scMTy))

transDataCase :: Env -> Atom -> Int -> [(Str, [(Str, Ty)], Exp)] -> Maybe Exp -> [Val] -> SpecState -> (FExp, SpecState)
transDataCase envS a layIdx alts mdef vs st0 =
  let Layout _ conLayouts _ = nth (spLayouts st0) layIdx
      go []     st acc = (reverse acc, st)
      go (al:r) st acc =
        let (al', st1) = transCaseAlt envS conLayouts vs al st
        in go r st1 (al' : acc)
      (alts', st1) = go alts st0 []
      (mdef', st2) =
        if length alts' == length conLayouts then (Nothing, st1)
        else case mdef of
               Just d  -> let (d', sA) = transApp envS d vs st1 in (Just d', sA)
               Nothing -> (Nothing, st1)
  in (FCase a alts' mdef', st2)

transCaseAlt :: Env -> [(Str, [MTy])] -> [Val] -> (Str, [(Str, Ty)], Exp) -> SpecState -> ((Int, [FVar], FExp), SpecState)
transCaseAlt envS conLayouts vs (conName, fbinds, body) st0 =
  let tbl = spTables st0
  in case lookupConInfo tbl conName of
       Nothing -> dieLoc (eLoc body) (strAppend "internal error: unknown con in case: " conName)
       Just ci ->
         let tag = ciTag ci
             (_, fmtys) = nth conLayouts tag
             mkFVars []              st acc = (reverse acc, st)
             mkFVars ((fn, mt) : rs) st acc =
               let (fv, st1) = freshFVar fn mt st
               in mkFVars rs st1 (fv : acc)
             (fvars, st1) = mkFVars (zip (map fst fbinds) fmtys) st0 []
             envAlt = Env (zip (map fst fbinds) (map (\fv -> VAtom (AVar fv)) fvars) ++ envVars envS)
                          (envOuterTys envS) (envInRegion envS)
             (body', st2) = transApp envAlt body vs st1
         in ((tag, fvars, body'), st2)

transVal :: Env -> Exp -> SpecState -> (Val, [(FVar, FExp)], SpecState)
transVal env e@(Exp ty loc node) st =
  let tbl = spTables st
      isStaticNullCon c ts =
        case lookupConInfo tbl c of
          Just ci -> not (ciNewtype ci) && null (ciFields ci) && dataHasFunField tbl (ciType ci) ts
          Nothing -> False
  in case node of
       CAnn _ inner -> transVal env inner st
       CCon c ts | isStaticNullCon c ts -> (VNullCon c ts, [], st)
       CVar x ->
         case lookupEnv loc x env of
           v@(VNullCon _ _) -> (v, [], st)
           v ->
             if not (isRepFunTy (tblTypeEnv tbl) ty) then
               case v of
                 VAtom a -> (VAtom a, [], st)
                 _ -> transValNormal env e st
             else (v, [], st)
       _ -> transValNormal env e st

transValNormal :: Env -> Exp -> SpecState -> (Val, [(FVar, FExp)], SpecState)
transValNormal env e@(Exp ty loc node) st =
  if not (isRepFunTy (tblTypeEnv (spTables st)) ty) then
    let (fe, st1) = transApp env e [] st
    in case fe of
         FAtom a -> (VAtom a, [], st1)
         _ ->
           let (mt, st2) = mtyOf loc ty st1
               (v,  st3) = freshFVar "tmp" mt st2
           in (VAtom (AVar v), [(v, fe)], st3)
  else
    case node of
      CVar x -> (lookupEnv loc x env, [], st)
      CLocalInst x ts ->
        case lookupEnv loc x env of
          VPolyLam _ _ tvs rhs otys cap ->
            let rhs' = substTysExp (zip tvs ts) rhs
                env' = Env cap (addUniqueTys otys ts) (envInRegion env)
            in transVal env' rhs' st
          VPolyRec uid lloc nms defs j otys cap ->
            (VClo (Clo (HPolyRec uid lloc nms defs j ts otys cap) []), [], st)
          v -> (v, [], st)
      CLetPoly uid x tvs rhs body ->
        let capVars = freeVarsExp rhs
            cap     = map (\v -> (v, lookupEnv loc v env)) (nubStr capVars)
            pv      = VPolyLam uid loc tvs rhs (envOuterTys env) cap
        in transVal (extendEnv x pv env) body st
      CLetRecPoly uid binds body ->
        let names = map (\(nm, _, _) -> nm) binds
            defs  = map (\(_, tvs, e1) -> (tvs, e1)) binds
            lams  = map snd defs
            _     = if all (\e1 -> isRepFunTy (tblTypeEnv (spTables st)) (eTy e1)) lams then ()
                    else dieLoc loc "recursive value bindings are not supported"
            capVars = filter (\v -> not (elemStr v names)) (concatMap freeVarsExp lams)
            cap     = map (\v -> (v, lookupEnv loc v env)) (nubStr capVars)
            recBinds = map (\(j, nm) -> (nm, VPolyRec uid loc names defs j (envOuterTys env) cap)) (zipIdx names)
            env' = Env (recBinds ++ envVars env) (envOuterTys env) (envInRegion env)
        in transVal env' body st
      CGlobal g ts ->
        (VClo (Clo (globalHead (spTables st) loc g ts ty) []), [], st)
      CCon c ts ->
        (VClo (Clo (HCon c ts) []), [], st)
      CApp f args ->
        case eNode f of
          CGlobal g _ ->
            if strEq g "FastPrelude.$" then
              case args of
                (f1 : restArgs) ->
                  let (f0, as0) = flattenCApp f1
                  in transVal env (Exp ty loc (CApp f0 (as0 ++ restArgs))) st
                [] -> transValApp env loc f args st
            else if isNewtypeUnwrapper st g then
              case args of
                [e1] -> transVal env e1 st
                (e1 : restArgs) -> transValApp env loc e1 restArgs st
                [] -> transValApp env loc f args st
            else if strEq g "FastPrelude.withRegion" && length args == 2 then
              etaExpandVal env e st
            else transValApp env loc f args st
          _ -> transValApp env loc f args st
      CLam lamLoc uid _ _ ->
        let lg  = LamGroup uid lamLoc [] [e]
            cap = map (\v -> (v, lookupEnv loc v env)) (nubStr (freeVarsExp e))
        in (VClo (Clo (HLam lg 0 (envOuterTys env) cap) []), [], st)
      CAnn _ inner -> transVal env inner st
      CAnnPoly _ _ _ inner -> transVal env inner st
      _ -> etaExpandVal env e st

transValApp :: Env -> SLoc -> Exp -> [Exp] -> SpecState -> (Val, [(FVar, FExp)], SpecState)
transValApp env loc f args st =
  let (avs, bArgs, st1) = transArgs env args st
      (vf,  bFun,  st2) = transVal env f st1
  in case vf of
       VClo (Clo h us) -> (VClo (Clo h (us ++ avs)), bArgs ++ bFun, st2)
       _               -> dieLoc loc "internal error: applying non-function value"

etaExpandVal :: Env -> Exp -> SpecState -> (Val, [(FVar, FExp)], SpecState)
etaExpandVal env e@(Exp ty loc _) st =
  let (paramTys, retTy) = repArrows (tblTypeEnv (spTables st)) ty
      (etaUid, st1) = freshEtaUid st
      params = map (\(idx, pt) -> (strConcat ["$eta_", showInt (negate etaUid), "_", showInt idx], pt)) (zipIdx paramTys)
      argExps = map (\(nm, pt) -> Exp pt loc (CVar nm)) params
      bodyExp = Exp retTy loc (CApp e argExps)
      lamExp  = Exp ty loc (CLam loc etaUid params bodyExp)
      lg      = LamGroup etaUid loc [] [lamExp]
      cap     = map (\v -> (v, lookupEnv loc v env)) (nubStr (freeVarsExp lamExp))
  in (VClo (Clo (HLam lg 0 (envOuterTys env) cap) []), [], st1)

transArgs :: Env -> [Exp] -> SpecState -> ([Val], [(FVar, FExp)], SpecState)
transArgs env args0 st0 =
  let go []     st vals binds = (reverse vals, binds, st)
      go (a:as) st vals binds =
        let (v, bs, st1) = transVal env a st
        in go as st1 (v : vals) (binds ++ bs)
  in go args0 st0 [] []

-- =========================================================================
-- Closure Application, Primitive Handling, and Function Memoization
-- =========================================================================

expectAtom :: SLoc -> Str -> Val -> Atom
expectAtom _   _   (VAtom a)      = a
expectAtom loc msg (VClo _)       = dieLoc loc msg
expectAtom loc msg (VNullCon _ _) = dieLoc loc msg
expectAtom loc msg (VPolyLam _ _ _ _ _ _) = dieLoc loc msg
expectAtom loc msg (VPolyRec _ _ _ _ _ _ _) = dieLoc loc msg

applyVal :: Bool -> SLoc -> Val -> [Val] -> SpecState -> (FExp, SpecState)
applyVal _     _   (VAtom a) [] st = (FAtom a, st)
applyVal _     loc (VAtom _) _  _  = dieLoc loc "internal error: atom applied to arguments"
applyVal inReg loc (VClo c)  vs st = applyClo inReg loc c vs st
applyVal _     loc (VNullCon c _) _ _ = dieLoc loc (strAppend "function value escapes into data: " c)
applyVal _     loc (VPolyLam _ _ _ _ _ _) _ _ = dieLoc loc "internal error: uninstantiated polymorphic local value"
applyVal _     loc (VPolyRec _ _ _ _ _ _ _) _ _ = dieLoc loc "internal error: uninstantiated polymorphic recursive local"

applyClo :: Bool -> SLoc -> Clo -> [Val] -> SpecState -> (FExp, SpecState)
applyClo inReg loc (Clo h us) vs st =
  let allArgs = us ++ vs
      ar = headArity (spTables st) h
  in if length allArgs == ar
     then callClo inReg loc h allArgs st
     else dieLoc loc (strConcat ["internal error: closure arity mismatch for ", headDisplayName h,
                                 ": expected ", showInt ar, ", got ", showInt (length allArgs)])

decimalBits :: Int -> Str -> Int
decimalBits = _primitive "fast.decimalBits"

-- Lift a specialized callback with an explicit index and its read-only
-- captures. Always produce a named entry, even for inlined lambdas/primitives.
specParallel :: SLoc -> Ty -> ParMode -> Atom -> Atom -> Val -> SpecState -> (FExp, SpecState)
specParallel loc ty mode workers source task st =
  let result = snd (repArrows (tblTypeEnv (spTables st)) ty)
      et = case result of
             TCon nm [t] | not (parReduces mode) && strEq nm tyConList -> t
             _ | parReduces mode && isIntTy result -> tyInt
             _ -> dieLoc loc "invalid parallel result type"
      (ret, st1) = mtyOf loc et st
      input = if parReadsList mode then
                case atomMTy source of
                  MList i -> case listElement (nth (spLayouts st1) i) of
                               Just t -> t
                               _ -> dieLoc loc "invalid parMap layout"
                  _ -> dieLoc loc "parMap requires a list"
              else MInt
      (index, st2) = freshFVar "index" input st1
      name = strAppend "worker_" (fst index)
      -- A window worker also receives the zero-based position of this
      -- slice in the input list. Neither the view nor its scratch escapes.
      (params, afterParams) = if parReadsWindows mode then
                                let (k, next) = freshFVar "ordinal" MInt st2
                                in ([index, k], next)
                              else ([index], st2)
      (task1, captures, st3) = freshenVal task afterParams
      (body, st4) = applyVal False loc task1 (map (\v -> VAtom (AVar v)) params) st3
      SpecState cp ls lm ds memo hc fs nf nv ne = st4
      fn = FFun name (params ++ captures) ret False body
  in (FParallel mode name workers source (leavesVal task),
      SpecState cp ls lm ds memo hc (fn : fs) nf nv ne)

callClo :: Bool -> SLoc -> Head -> [Val] -> SpecState -> (FExp, SpecState)
callClo inReg loc h vs st =
  case h of
    HPrim p ty ploc ->
      let eloc = orLoc ploc loc
      in if strStartsWith "ffi.import:" p then
           let ent = strDrop 11 p
               te  = tblTypeEnv (spTables st)
               (argDescs, retDesc, isIO) = splitFfiType eloc te ty
               cVals = if isIO && not (null vs) then init vs else vs
               cAtoms = map (expectAtom eloc "function value passed to foreign import") cVals
           in if strStartsWith "&" ent then
                (FPrim (strAppend "ffi.addr:" (strDrop 1 ent)) [], st)
              else if strEq ent "dynamic" then
                case argDescs of
                  (fpDesc : callArgDescs) | strEq fpDesc "ptr" ->
                    (FPrim (strConcat ["ffi.dyn:", retDesc, ":", strJoin "," callArgDescs]) cAtoms, st)
                  _ -> dieLoc eloc "foreign import dynamic requires FunPtr as first argument"
              else
                (FPrim (strConcat ["ffi.call:", ent, ":", retDesc, ":", strJoin "," argDescs]) cAtoms, st)
         else if elemStr p ["fast.parGenerate", "fast.parChannel", "fast.parMap", "fast.parSumMap", "fast.parSumIndices", "fast.parWindowSum"] then
           if not inReg then dieLoc eloc "parallel scope requires withRegion and cannot be nested in a worker"
           else case vs of
             [VAtom w, VAtom n, task] | strEq p "fast.parGenerate" -> specParallel eloc ty ParRange w n task st
             [VAtom w, VAtom n, task] | strEq p "fast.parSumIndices" -> specParallel eloc ty ParRangeSum w n task st
             [VAtom w, task, VAtom xs] | strEq p "fast.parMap" -> specParallel eloc ty ParMap w xs task st
             [VAtom w, task, VAtom xs] | strEq p "fast.parSumMap" -> specParallel eloc ty ParMapSum w xs task st
             [VAtom w, task, VAtom xs] | strEq p "fast.parWindowSum" -> specParallel eloc ty ParWindowSum w xs task st
             [task] | strEq p "fast.parChannel" -> specParallel eloc ty ParChannel (AInt 2) (AInt 2) task st
             _ -> dieLoc eloc "invalid parallel primitive arguments"
         else if strEq p "fast.withRegion" then
           case vs of
             [capV, actV, wV] ->
               let capA = expectAtom eloc "withRegion capacity must be an Int" capV
                   _    = expectAtom eloc "withRegion world token must be unit" wV
                   retTy = dropRepArrows (tblTypeEnv (spTables st)) 3 ty
                   (retMTy, st1) = mtyOf eloc retTy st
               in if not (isRegionFree (spLayouts st1) retMTy) || hasAddress (spTables st) retTy
                  then dieLoc eloc (strConcat ["value of type ", showTy retTy, " escapes region"])
                  else
                    let (body, st2) = applyVal True eloc actV [wV] st1
                    in (FRegion capA body, st2)
             (_ : _ : _ : _ : _) -> dieLoc eloc "function value escapes region"
             _ -> dieLoc eloc "internal error: fast.withRegion arity mismatch"
         else if strEq p "fast.panic" then
           case vs of
             (msgV : _) -> (FPanic (expectAtom eloc "panic message must be a Str" msgV), st)
             []         -> dieLoc eloc "internal error: fast.panic with 0 args"
         else if strEq p "fast.exit" then
           case vs of
             (codeV : _ : _) -> (FExit (expectAtom eloc "exitWith code must be an Int" codeV), st)
             _               -> dieLoc eloc "internal error: fast.exit arity mismatch"
         else if strEq p "fast.newRef" then
           if not inReg
           then dieLoc eloc "allocation outside of any region (wrap the computation in withRegion)"
           else
             let atoms = map (expectAtom eloc "function value passed to newRef") vs
             in case atoms of
                  [valA, _] ->
                    if not (isRegionFree (spLayouts st) (atomMTy valA)) || hasAddress (spTables st) (nth (fst (tyArrows ty)) 0)
                    then dieLoc eloc "Ref contents must be region-free"
                    else (FPrim "fast.newRef" atoms, st)
                  _ -> dieLoc eloc "internal error: fast.newRef arity mismatch"
         else if strEq p "fast.writeRef" then
           let atoms = map (expectAtom eloc "function value passed to writeRef") vs
           in case atoms of
                [_, valA, _] ->
                  if not (isRegionFree (spLayouts st) (atomMTy valA)) || hasAddress (spTables st) (nth (fst (tyArrows ty)) 1)
                  then dieLoc eloc "Ref contents must be region-free"
                  else (FPrim "fast.writeRef" atoms, st)
                _ -> dieLoc eloc "internal error: fast.writeRef arity mismatch"
         else if strEq p "fast.ioZero" || strEq p "fast.zeroVal" then
           (FPrim p [AUnit], st)
         else if strEq p "fast.intIdentity" || strEq p "fast.strIdentity" then
           case vs of
             [VAtom a] -> (FAtom a, st)
             _ -> dieLoc eloc "invalid identity primitive argument"
         else if strEq p "fast.strToChars" then
           case vs of
             [VAtom (AStr s)] ->
               let (mt, st1) = mtyOf eloc (TCon tyConList [tyChar]) st
               in if strNull s then (FConstCell mt 0, st1)
                  else (FAtom (AStrList mt s), st1)
             [VAtom a] ->
               if not inReg then dieLoc eloc "allocation outside of any region (wrap the computation in withRegion)"
               else (FPrim p [a], st)
             _ -> dieLoc eloc "invalid strToChars argument"
         else if strEq p "fast.strFromChars" then
           case vs of
             [VAtom (AStrList _ s)] -> (FAtom (AStr s), st)
             [VAtom a] ->
               if not inReg then dieLoc eloc "allocation outside of any region (wrap the computation in withRegion)"
               else (FPrim p [a], st)
             _ -> dieLoc eloc "invalid strFromChars argument"
         else if strEq p "fast.f32.parse" || strEq p "fast.f64.parse" then
           let w = if strEq p "fast.f32.parse" then F32 else F64
           in case vs of
                [VAtom a@(AStr s)] ->
                  let bits = decimalBits (fpBits w) s
                  in if bits == -1 then (FPrim p [a], st) else (FAtom (AFloat w bits), st)
                [VAtom a] -> (FPrim p [a], st)
                _ -> dieLoc eloc "invalid fromDecimal argument"
         else if not (isSupportedPrim p) then
           dieLoc eloc (strConcat ["primitive '", p, "' is not supported by the FastHs backend"])
         else if isAllocPrim p && not inReg then
           dieLoc eloc "allocation outside of any region (wrap the computation in withRegion)"
         else
           let msg = strConcat ["function value passed to primitive '", p, "'"]
               atoms = map (expectAtom eloc msg) vs
           in (FPrim p atoms, st)

    HCon c ts ->
      let tbl = spTables st
      in case lookupConInfo tbl c of
           Nothing -> dieLoc loc (strAppend "internal error: missing con " c)
           Just ci ->
             if ciNewtype ci then
               case vs of
                 (v0 : rest) ->
                   let v0' = if null (ciRank2Vars ci) then v0
                             else
                               case valTypeMaybe tbl v0 of
                                 Nothing -> v0
                                 Just vt0 ->
                                   let (pTys, _) = repArrows (tblTypeEnv tbl) vt0
                                       rkSub = inferRank2Sub tbl pTys rest
                                   in substValTys rkSub v0
                   in applyVal inReg loc v0' rest st
                 []          -> dieLoc loc "internal error: newtype constructor with 0 args"
             else
               let atoms = map (\(idx, v) ->
                                  expectAtom loc (strConcat ["function value escapes into data: constructor '", c, "' field ", showInt idx]) v)
                               (zipIdx vs)
                   (mt, st1) = mtyOf loc (TCon (ciType ci) ts) st
                   boxed rep =
                     if null atoms then (FConstCell rep (ciTag ci), st1)
                     else if inReg then (FAlloc rep (ciTag ci) atoms, st1)
                     else dieLoc loc "allocation outside of any region (wrap the computation in withRegion)"
               in case mt of
                    MUnit   -> (FAtom AUnit, st1)
                    MData _ -> (FCon mt (ciTag ci) atoms, st1)
                    MBox _  -> boxed mt
                    MList _ -> boxed mt
                    _ -> dieLoc loc (strAppend "internal error: unexpected constructor type " (showMTy mt))

    HGlobal _ _  -> callInst inReg h vs st
    HLam _ _ _ _ -> callInst inReg h vs st
    HPolyRec _ _ _ _ _ _ _ _ -> callInst inReg h vs st

isVCloVal :: Val -> Bool
isVCloVal (VClo _) = True
isVCloVal _        = False

isTrivialWrapperBody :: Str -> Exp -> Bool
isTrivialWrapperBody self e0 =
  let strip (Exp _ _ (CAnn _ e)) = strip e
      strip e = e
      isNoDef Nothing = True
      isNoDef (Just d) = case strip d of { Exp _ _ (CTrap _) -> True; _ -> False }
      cost e =
        case strip e of
          Exp _ _ (CVar _)         -> 1
          Exp _ _ (CGlobal g2 _)   -> if strEq g2 self then 999 else 1
          Exp _ _ (CCon _ _)       -> 1
          Exp _ _ (CLit _)         -> 1
          Exp _ _ (CChar _)        -> 1
          Exp _ _ (CStr _)         -> 1
          Exp _ _ (CLam _ _ _ b)   -> 1 + cost b
          Exp _ _ (CApp f as)      -> 1 + cost f + sum (map cost as)
          Exp _ _ (CLet _ rhs b)   ->
            case strip rhs of
              Exp _ _ (CVar _) -> cost b
              _                -> 1 + cost rhs + cost b
          Exp _ _ (CCase sc _ [(_, _, b)] md) | isNoDef md -> 1 + cost sc + cost b
          _                        -> 999
  in cost e0 <= 24

hasAnyGlobal :: Exp -> Bool
hasAnyGlobal (Exp _ _ nd) =
  case nd of
    CGlobal _ _     -> True
    CAnn _ e        -> hasAnyGlobal e
    CLam _ _ _ b    -> hasAnyGlobal b
    CApp f as       -> hasAnyGlobal f || any hasAnyGlobal as
    CLet _ rhs b    -> hasAnyGlobal rhs || hasAnyGlobal b
    CIf c t e       -> hasAnyGlobal c || hasAnyGlobal t || hasAnyGlobal e
    CCase sc _ as d -> hasAnyGlobal sc || any (\(_, _, b) -> hasAnyGlobal b) as ||
                       (case d of { Just e -> hasAnyGlobal e; Nothing -> False })
    CLetRec _ bs b  -> any (\(_, e) -> hasAnyGlobal e) bs || hasAnyGlobal b
    _               -> False

canInlineHead :: SpecState -> Head -> [Val] -> Bool
canInlineHead st (HGlobal g _) vs =
  let isNewtypeFunWrap e0 =
        let strip (Exp _ _ (CAnn _ e)) = strip e
            strip e = e
        in isRepFunTy (tblTypeEnv (spTables st)) (eTy e0) &&
           (case strip e0 of
              Exp _ _ (CApp (Exp _ _ (CCon c _)) _) ->
                case lookupConInfo (spTables st) c of
                  Just ci -> ciNewtype ci
                  Nothing -> False
              Exp _ _ (CLam _ _ _ b) -> isNewtypeFunWrap b
              _ -> False)
  in length (spDataStack st) < 16 &&
     (case smLookup g (cpGlobals (spCore st)) of
        Just (_, body0) ->
          (not (hasAnyGlobal body0) || not (elemStr (strAppend "$inl:" g) (spDataStack st))) &&
          (any isVCloVal vs || isNewtypeFunWrap body0) &&
          isTrivialWrapperBody g body0
        Nothing         -> False)
canInlineHead st (HLam lg j _ _) _ =
  null (lgNames lg) &&
  length (spDataStack st) < 16 &&
  isTrivialWrapperBody "" (nth (lgLams lg) j)
canInlineHead _ _ _ = False

ensureGlobalCore :: Str -> SpecState -> SpecState
ensureGlobalCore g st@(SpecState (cp,fusion) ls lm ds memo hc fs n nv ne) =
  if smMember g (cpGlobals cp) then st
  else SpecState (inferOneGlobal cp g,fusion) ls lm ds memo hc fs n nv ne

callInst :: Bool -> Head -> [Val] -> SpecState -> (FExp, SpecState)
callInst inReg h vs stRaw =
  let st = case h of { HGlobal g _ -> ensureGlobalCore g stRaw; _ -> stRaw }
      tbl = spTables st
      ht0 = headType tbl h
      (paramTys0, retTy0) = repArrows (tblTypeEnv tbl) ht0
      rkSub = if null (freeTyVarsTy retTy0) then []
              else inferRank2Sub tbl paramTys0 vs
  in if canInlineHead st h vs then
       let tag = case h of { HGlobal g _ -> strAppend "$inl:" g; _ -> "$inl:" }
           SpecState cp ls lm ds memo hc fs n nv ne = st
           stIn = SpecState cp ls lm (tag : ds) memo hc fs n nv ne
           (body, stOut) = instBody inReg rkSub h vs stIn
           SpecState cp2 ls2 lm2 ds2 memo2 hc2 fs2 n2 nv2 ne2 = stOut
       in (body, SpecState cp2 ls2 lm2 (drop 1 ds2) memo2 hc2 fs2 n2 nv2 ne2)
     else
       let hid = headIdentityKey h
           key = SpecKey inReg rkSub h vs
       in case lookupSpec hid key (spMemo st) of
            Just fnName ->
              (FCall fnName (leavesHead h ++ concatMap leavesVal vs), st)
            Nothing ->
              if not (checkLimits st h vs) then die "unbounded specialization"
              else
                let SpecState cp ls lm ds memo hc fs n nv ne = st
                    fnName = strConcat ["fh", showInt n, "_", headShortName h]
                    oldCnt = case smLookup hid hc of { Just k -> k; Nothing -> 0 }
                    st1 = SpecState cp ls lm [] (insertSpec hid key fnName memo) (smInsert hid (oldCnt + 1) hc) fs (n + 1) nv ne
                    (h', ps1, st2) = freshenHead h st1
                    (vs', pss, st3) = freshenVals vs st2
                    params = ps1 ++ pss
                    retTy1 = substTy rkSub retTy0
                    (retMTy, st4) = mtyOf (headLoc h) retTy1 st3
                    (body, st5) = instBody inReg rkSub h' vs' st4
                    SpecState cpE lsE lmE _ memoE hcE fsE nE nvE neE = st5
                    st6 = SpecState cpE lsE lmE ds memoE hcE (FFun fnName params retMTy inReg body : fsE) nE nvE neE
                in (FCall fnName (leavesHead h ++ concatMap leavesVal vs), st6)

-- A long do block builds a right spine of partially applied IO (>>)
-- closures before specialization. Count those links independently. Each
-- action, the final continuation and every other closure retain the
-- ordinary shape limit. This changes admission only, never call order.
boundedIOSequence :: Head -> [Val] -> Bool
boundedIOSequence (HGlobal name _) [first,rest,VAtom _] =
  let op = "FastPrelude.>>$inst$FastPrelude.IO"
      shallow v = valDepth v <= maxShapeDepth
      fits left (VClo (Clo (HGlobal g _) [x,xs])) | strEq g op =
        left > 1 && shallow x && fits (left-1) xs
      fits left v = left > 0 && shallow v
  in strEq name op && shallow first && fits 255 rest
boundedIOSequence _ _ = False

checkLimits :: SpecState -> Head -> [Val] -> Bool
checkLimits st h vs =
  let hid = headIdentityKey h
      cnt = case smLookup hid (spHeadCounts st) of { Just k -> k; Nothing -> 0 }
      depth = max (headDepth h) (foldl max 0 (map valDepth vs))
      tdepth = headTyDepth h
      total = spNextFun st
  in if cnt >= maxInstancesPerHead || (depth > maxShapeDepth && not (boundedIOSequence h vs))
        || tdepth > maxShapeDepth || total >= maxTotalInstances
     then dieLoc (headLoc h) (strConcat ["unbounded specialization of '", headDisplayName h,
                                         "': function arguments or types grow on recursive calls"])
     else True

instBody :: Bool -> [(Str, Ty)] -> Head -> [Val] -> SpecState -> (FExp, SpecState)
instBody inReg rkSub (HGlobal g ts) vs st =
  let (Scheme tvs _ _, body0) = getGlobalCore (spCore st) g
      body1 = substTysExp (zip tvs ts) body0
      body  = if null rkSub then body1 else substTysExp rkSub body1
      otys  = if null rkSub then ts else addUniqueTys (map (substTy rkSub) ts) (map snd rkSub)
  in transApp (Env [] otys inReg) body vs st
instBody inReg rkSub (HLam lg j outerTys envFresh) vs st =
  let selfBinds = map (\(k, nm) -> (nm, VClo (Clo (HLam lg k outerTys envFresh) []))) (zipIdx (lgNames lg))
      lam0 = nth (lgLams lg) j
      lam  = if null rkSub then lam0 else substTysExp rkSub lam0
      otys = if null rkSub then outerTys else addUniqueTys (map (substTy rkSub) outerTys) (map snd rkSub)
      cap  = if null rkSub then envFresh else map (\(nm, v) -> (nm, substValTys rkSub v)) envFresh
      env  = Env (selfBinds ++ cap) otys inReg
  in transApp env lam vs st
instBody inReg rkSub (HPolyRec uid lloc nms defs j ts outerTys envFresh) vs st =
  let (tvsJ, lam0) = nth defs j
      lam1 = substTysExp (zip tvsJ ts) lam0
      lam  = if null rkSub then lam1 else substTysExp rkSub lam1
      otys0 = addUniqueTys outerTys ts
      otys  = if null rkSub then otys0 else addUniqueTys (map (substTy rkSub) otys0) (map snd rkSub)
      cap   = if null rkSub then envFresh else map (\(nm, v) -> (nm, substValTys rkSub v)) envFresh
      selfBinds = map (\(k, nm) -> (nm, VPolyRec uid lloc nms defs k outerTys cap)) (zipIdx nms)
      env   = Env (selfBinds ++ cap) otys inReg
  in transApp env lam vs st
instBody _ _ h _ _ =
  dieLoc (headLoc h) (strAppend "internal error: instBody on non-function head: " (headDisplayName h))

-- =========================================================================
-- Shape Keys, Depths, Freshening, and Leaf Extraction
-- =========================================================================

-- Structural specialization table. The bucket is only a lookup hint.
-- Compare the full shape, including nested closure environments. Values
-- of runtime leaves are arguments of the residual call, not part of its key.
data SpecKey = SpecKey Bool [(Str,Ty)] Head [Val]
data KeyPool = KeyPool (StrMap Str) (StrMap [Ty])
data Memo = Memo (StrMap [(SpecKey,Str)]) KeyPool

emptyMemo :: Memo
emptyMemo = Memo smEmpty (KeyPool smEmpty smEmpty)

sameList :: (a -> a -> Bool) -> [a] -> [a] -> Bool
sameList _ [] [] = True
sameList eq (x:xs) (y:ys) = eq x y && sameList eq xs ys
sameList _ _ _ = False

sameBinding :: (a -> a -> Bool) -> (Str,a) -> (Str,a) -> Bool
sameBinding eq (s,x) (t,y) = strEq s t && eq x y

sameCaptures :: [(Str,Val)] -> [(Str,Val)] -> Bool
sameCaptures xs ys = sameList (sameBinding sameValShape) xs ys

sameValShape :: Val -> Val -> Bool
sameValShape (VAtom a) (VAtom b) = mtyEq (atomMTy a) (atomMTy b)
sameValShape (VClo (Clo h xs)) (VClo (Clo g ys)) =
  sameHeadShape h g && sameList sameValShape xs ys
sameValShape (VNullCon c ts) (VNullCon d us) = strEq c d && tyListEq ts us
sameValShape (VPolyLam i _ _ _ ts cap) (VPolyLam j _ _ _ us env) =
  i == j && tyListEq ts us && sameCaptures cap env
sameValShape (VPolyRec i _ _ _ k ts cap) (VPolyRec j _ _ _ l us env) =
  i == j && k == l && tyListEq ts us && sameCaptures cap env
sameValShape _ _ = False

sameHeadShape :: Head -> Head -> Bool
sameHeadShape (HGlobal g ts) (HGlobal h us) = strEq g h && tyListEq ts us
sameHeadShape (HCon c ts) (HCon d us) = strEq c d && tyListEq ts us
sameHeadShape (HPrim p t _) (HPrim q u _) = strEq p q && tyEq t u
sameHeadShape (HLam a i ts cap) (HLam b j us env) =
  lgUid a == lgUid b && i == j && tyListEq ts us && sameCaptures cap env
sameHeadShape (HPolyRec a _ _ _ i ts os cap) (HPolyRec b _ _ _ j us ps env) =
  a == b && i == j && tyListEq ts us && tyListEq os ps && sameCaptures cap env
sameHeadShape _ _ = False

lookupSpec :: Str -> SpecKey -> Memo -> Maybe Str
lookupSpec bucket (SpecKey reg sub h vs) (Memo table _) =
  let find [] = Nothing
      find ((SpecKey other vars g ws,name):rest) =
        if reg == other && sameList (sameBinding tyEq) sub vars &&
           sameHeadShape h g && sameList sameValShape vs ws
        then Just name else find rest
  in case smLookup bucket table of { Nothing -> Nothing; Just xs -> find xs }

-- Scope sharing to one specialization run. Each identifier and common
-- type is retained once in the pool, populated only on a cache miss.
internSymbol :: Str -> KeyPool -> (Str,KeyPool)
internSymbol s pool@(KeyPool syms tys) =
  case smLookup s syms of
    Just name -> (name,pool)
    Nothing -> (s,KeyPool (smInsert s s syms) tys)

internTypes :: [Ty] -> KeyPool -> ([Ty],KeyPool)
internTypes [] pool = ([],pool)
internTypes (t:ts) pool =
  let (a,p) = internType t pool
      (as,q) = internTypes ts p
  in (a:as,q)

internType :: Ty -> KeyPool -> (Ty,KeyPool)
internType ty pool@(KeyPool _ tys) =
  let bucket = case ty of
        TCon c _ -> c
        TVar v -> v
        TFun _ _ -> "->"
        TApp _ _ -> "$app"
        TMeta _ -> "$meta"
      insert t (KeyPool syms table) =
        let prev = case smLookup bucket table of { Just xs -> xs; _ -> [] }
        in (t,KeyPool syms (smInsert bucket (t:prev) table))
      pair con a b =
        let (x,p) = internType a pool
            (y,q) = internType b p
        in insert (con x y) q
      build [] = case ty of
        TCon c ts ->
          let (name,p) = internSymbol c pool
              (args,q) = internTypes ts p
          in insert (TCon name args) q
        TVar v -> let (name,p) = internSymbol v pool in insert (TVar name) p
        TFun a b -> pair TFun a b
        TApp a b -> pair TApp a b
        TMeta _ -> insert ty pool
      build (t:rest) = if tyEq t ty then (t,pool) else build rest
  in build (case smLookup bucket tys of { Just xs -> xs; _ -> [] })

insertSpec :: Str -> SpecKey -> Str -> Memo -> Memo
insertSpec bucket (SpecKey reg sub h vs) name (Memo table pool) =
  let named con s ts =
        let (sym,p) = internSymbol s pool
            (args,q) = internTypes ts p
        in (con sym args,q)
      (canonical,next) = case h of
        HGlobal g ts -> named HGlobal g ts
        HCon c ts -> named HCon c ts
        HPrim p t loc ->
          let (sym,a) = internSymbol p pool
              (ty,b) = internType t a
          in (HPrim sym ty loc,b)
        HLam lg i ts cap -> let (args,p) = internTypes ts pool in (HLam lg i args cap,p)
        HPolyRec uid loc vars body i ts os cap ->
          let (args,p) = internTypes ts pool
              (outer,q) = internTypes os p
          in (HPolyRec uid loc vars body i args outer cap,q)
      prev = case smLookup bucket table of { Just xs -> xs; _ -> [] }
      key = SpecKey reg sub canonical vs
  in Memo (smInsert bucket ((key,name):prev) table) next

valDepth :: Val -> Int
valDepth (VAtom _)           = 0
valDepth (VClo (Clo h args)) = 1 + max (headDepth h) (foldl max 0 (map valDepth args))
valDepth (VNullCon _ _)      = 0
valDepth (VPolyLam _ _ _ _ _ cap) = 1 + foldl (\m (_, v) -> max m (valDepth v)) 0 cap
valDepth (VPolyRec _ _ _ _ _ _ cap) = 1 + foldl (\m (_, v) -> max m (valDepth v)) 0 cap

headDepth :: Head -> Int
headDepth (HLam _ _ _ cap) = foldl (\m (_, v) -> max m (valDepth v)) 0 cap
headDepth (HPolyRec _ _ _ _ _ _ _ cap) = foldl (\m (_, v) -> max m (valDepth v)) 0 cap
headDepth _                = 0

tyDepth :: Ty -> Int
tyDepth (TCon _ ts) = 1 + foldl max 0 (map tyDepth ts)
tyDepth (TFun a b)  = 1 + max (tyDepth a) (tyDepth b)
tyDepth (TApp a b)  = 1 + max (tyDepth a) (tyDepth b)
tyDepth _           = 1

headTyDepth :: Head -> Int
headTyDepth (HGlobal _ ts)  = foldl max 0 (map tyDepth ts)
headTyDepth (HCon _ ts)     = foldl max 0 (map tyDepth ts)
headTyDepth (HLam _ _ ts _) = foldl max 0 (map tyDepth ts)
headTyDepth (HPolyRec _ _ _ _ _ ts otys _) = max (foldl max 0 (map tyDepth ts)) (foldl max 0 (map tyDepth otys))
headTyDepth _               = 0

freshenCap :: [(Str, Val)] -> SpecState -> ([(Str, Val)], [FVar], SpecState)
freshenCap cap0 st0 =
  let go []          st cAcc pAcc = (reverse cAcc, pAcc, st)
      go ((i, v):rs) st cAcc pAcc =
        let (v', ps, st1) = freshenVal v st
        in go rs st1 ((i, v') : cAcc) (pAcc ++ ps)
  in go cap0 st0 [] []

freshenVal :: Val -> SpecState -> (Val, [FVar], SpecState)
freshenVal (VAtom a) st =
  let (v, st1) = freshFVar "arg" (atomMTy a) st
  in (VAtom (AVar v), [v], st1)
freshenVal (VClo (Clo h args)) st =
  let (h', ps1, st1)    = freshenHead h st
      (args', ps2, st2) = freshenVals args st1
  in (VClo (Clo h' args'), ps1 ++ ps2, st2)
freshenVal v@(VNullCon _ _) st = (v, [], st)
freshenVal (VPolyLam uid lloc tvs rhs otys cap) st =
  let (cap', ps, st1) = freshenCap cap st
  in (VPolyLam uid lloc tvs rhs otys cap', ps, st1)
freshenVal (VPolyRec uid lloc nms defs j otys cap) st =
  let (cap', ps, st1) = freshenCap cap st
  in (VPolyRec uid lloc nms defs j otys cap', ps, st1)

freshenVals :: [Val] -> SpecState -> ([Val], [FVar], SpecState)
freshenVals vs0 st0 =
  let go []     st vAcc pAcc = (reverse vAcc, pAcc, st)
      go (v:vs) st vAcc pAcc =
        let (v', ps, st1) = freshenVal v st
        in go vs st1 (v' : vAcc) (pAcc ++ ps)
  in go vs0 st0 [] []

freshenHead :: Head -> SpecState -> (Head, [FVar], SpecState)
freshenHead (HLam lg j ts cap) st =
  let (cap', ps, st1) = freshenCap cap st
  in (HLam lg j ts cap', ps, st1)
freshenHead (HPolyRec uid lloc nms defs j ts otys cap) st =
  let (cap', ps, st1) = freshenCap cap st
  in (HPolyRec uid lloc nms defs j ts otys cap', ps, st1)
freshenHead h st = (h, [], st)

leavesVal :: Val -> [Atom]
leavesVal (VAtom a)           = [a]
leavesVal (VClo (Clo h args)) = leavesHead h ++ concatMap leavesVal args
leavesVal (VNullCon _ _)      = []
leavesVal (VPolyLam _ _ _ _ _ cap) = concatMap (\(_, v) -> leavesVal v) cap
leavesVal (VPolyRec _ _ _ _ _ _ cap) = concatMap (\(_, v) -> leavesVal v) cap

leavesHead :: Head -> [Atom]
leavesHead (HLam _ _ _ cap) = concatMap (\(_, v) -> leavesVal v) cap
leavesHead (HPolyRec _ _ _ _ _ _ _ cap) = concatMap (\(_, v) -> leavesVal v) cap
leavesHead _                = []

-- =========================================================================
-- Pretty Printer for --dump-first
-- =========================================================================

showFProg :: FProg -> Str
showFProg (FProg layouts funs mainFn _) =
  strConcat
    [ "=== Layouts ===\n"
    , strConcat (map (\(i, Layout nm cons boxed) ->
                        strConcat [ "L", showInt i, if boxed then " [boxed] " else " [val] "
                                  , "(", nm, ") = "
                                  , strJoin " | " (map (\(c, fs) -> strConcat [c, "(", strJoin ", " (map showMTy fs), ")"]) cons)
                                  , "\n"
                                  ]) (zipIdx layouts))
    , "\n=== Entry: ", mainFn, " ===\n\n"
    , strConcat (map showFFun funs)
    ]

showFFun :: FFun -> Str
showFFun (FFun nm ps ret inReg body) =
  strConcat
    [ "fun ", nm, if inReg then " [region]" else ""
    , "(", strJoin ", " (map (\(n, t) -> strConcat [n, ":", showMTy t]) ps)
    , ") -> ", showMTy ret, " =\n  "
    , showFExp 2 body, "\n\n"
    ]

showAtom :: Atom -> Str
showAtom (AVar (n, _)) = n
showAtom (AInt k)      = showInt k
showAtom (AFloat w k)  = strConcat [showMTy (MFloat w), " bits(", showInt k, ")"]
showAtom (ABool b)     = if b then "true" else "false"
showAtom AUnit         = "()"
showAtom (AStr s)       = strConcat ["\"", s, "\""]
showAtom (AStrList _ s) = strConcat ["\"", s, "\"L"]

indentStr :: Int -> Str
indentStr n = strFromChars (replicate n ' ')

showFExp :: Int -> FExp -> Str
showFExp ind e =
  let pad = indentStr ind
  in case e of
       FAtom a -> showAtom a
       FParallel _ f w n as -> strConcat ["parallel ", f, "(", strJoin ", " (map showAtom (w : n : as)), ")"]
       FCall f as -> strConcat [f, "(", strJoin ", " (map showAtom as), ")"]
       FPrim p as -> strConcat ["prim[", p, "](", strJoin ", " (map showAtom as), ")"]
       FCon t tag as -> strConcat ["con ", showMTy t, "#", showInt tag, "(", strJoin ", " (map showAtom as), ")"]
       FAlloc t tag as -> strConcat ["alloc ", showMTy t, "#", showInt tag, "(", strJoin ", " (map showAtom as), ")"]
       FConstCell t tag -> strConcat ["const_cell ", showMTy t, "#", showInt tag]
       FRegion cap b -> strConcat ["withRegion(", showAtom cap, ") {\n", indentStr (ind + 2), showFExp (ind + 2) b, "\n", pad, "}"]
       FLet (n, t) rhs b ->
         strConcat ["let ", n, ":", showMTy t, " = ", showFExp (ind + 2) rhs, "\n", pad, "in ", showFExp ind b]
       FIf c t f ->
         strConcat ["if ", showAtom c, "\n", pad, "then ", showFExp (ind + 2) t, "\n", pad, "else ", showFExp (ind + 2) f]
       FCase a alts md ->
         strConcat
           [ "case ", showAtom a, " of\n"
           , strConcat (map (\(tag, vs, b) ->
                               strConcat [ indentStr (ind + 2), "tag", showInt tag, "("
                                         , strJoin ", " (map (\(n, t) -> strConcat [n, ":", showMTy t]) vs)
                                         , ") -> ", showFExp (ind + 4) b, "\n"
                                         ]) alts)
           , case md of
               Nothing -> ""
               Just d  -> strConcat [indentStr (ind + 2), "_ -> ", showFExp (ind + 4) d]
           ]
       FTrap m  -> strConcat ["trap(\"", m, "\")"]
       FPanic a -> strConcat ["panic(", showAtom a, ")"]
       FExit a  -> strConcat ["exit(", showAtom a, ")"]
