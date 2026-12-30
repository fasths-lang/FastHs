module Fhs.LLVM where
import Fhs.Util
import Fhs.Version (fastHsVersion)
import Fhs.StrMap
import Fhs.IntMap (imFromList, imLookup)
import Fhs.Types
import Fhs.Spec (FExport(..))
import Fhs.Mir
import Fhs.MirFunctions (equivalent)
import Fhs.Simd
import Fhs.MirMemory

-- =========================================================================
-- Streaming LLVM IR Emitter (writes directly to fd, function by function)
-- =========================================================================

-- EmitState layouts curRet nextTmp nextLbl msgMap msgList strMap strList strListMap strListDefs cellMap cellList terminated loopHead slots ssa curLbl callPlan
data LoopInfo = LoopInfo Bool (Maybe (Str,Str)) [(Int,Int)] Memory

-- Calling conventions, requested budget, cyclic SCCs and caller SCC.
-- A caller outside a recursive component has index -1.
-- Map the operands of each verified row and panel loop to its ABI.
data CallPlan = CallPlan (StrMap ()) Int (StrMap Int) Int (StrMap [Int],StrMap [Int]) Returns ReturnBuffer (StrMap ())

data EmitState = EmitState
  [Layout]
  MTy
  Int
  Int
  (StrMap Str)
  [(Str, Str)]
  (StrMap (Str, Int))
  [(Str, (Str, Int))]
  (StrMap (Str, Int))
  [(Str, (Str, Int))]
  (StrMap Str)
  [(Int, Int, Str)]
  Bool
  LoopInfo
  (StrMap ())
  (StrMap Str)
  Str
  CallPlan

esLayouts :: EmitState -> [Layout]
esLayouts (EmitState ls _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _) = ls

esCurRet :: EmitState -> MTy
esCurRet (EmitState _ r _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _) = r

esTerminated :: EmitState -> Bool
esTerminated (EmitState _ _ _ _ _ _ _ _ _ _ _ _ t _ _ _ _ _) = t

esLoopHead :: EmitState -> Maybe (Str,Str)
esLoopHead (EmitState _ _ _ _ _ _ _ _ _ _ _ _ _ (LoopInfo _ lh _ _) _ _ _ _) = lh

esSlots :: EmitState -> StrMap ()
esSlots (EmitState _ _ _ _ _ _ _ _ _ _ _ _ _ _ sl _ _ _) = sl

esSsa :: EmitState -> StrMap Str
esSsa (EmitState _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ ssa _ _) = ssa

esCurLbl :: EmitState -> Str
esCurLbl (EmitState _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ lbl _) = lbl

esCalls :: EmitState -> CallPlan
esCalls (EmitState _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ plan) = plan

esFastCc :: EmitState -> StrMap ()
esFastCc st = let CallPlan fc _ _ _ _ _ _ _ = esCalls st in fc

esMemory :: EmitState -> Memory
esMemory (EmitState _ _ _ _ _ _ _ _ _ _ _ _ _ (LoopInfo _ _ _ mem) _ _ _ _) = mem

emitTagType :: EmitState -> Layout -> Str
emitTagType st = let Memory passes _ _ _ = esMemory st in tagType passes

setCurFun :: MFun -> MTy -> StrMap () -> StrMap Str -> EmitState -> EmitState
setCurFun f ret slots ssa (EmitState ls _ _ nl mm ml sm sl slm sld cm cl _ (LoopInfo on hd tags mem) _ _ _ (CallPlan fc depth groups _ rows buffers _ _)) =
  let current = functionMemory ls f mem
      info = LoopInfo on hd tags current
      caller = case smLookup (mfName f) groups of { Just i -> i; Nothing -> -1 }
      plan = case smLookup (mfName f) buffers of { Just b -> b; Nothing -> Observer }
  in EmitState ls ret 0 nl mm ml sm sl slm sld cm cl False info slots ssa "entry" (CallPlan fc depth groups caller rows buffers plan (directElements f current plan))

setTerminated :: Bool -> EmitState -> EmitState
setTerminated t (EmitState ls r nt nl mm ml sm sl slm sld cm cl _ lh slots ssa lbl fc) =
  EmitState ls r nt nl mm ml sm sl slm sld cm cl t lh slots ssa lbl fc

setLoopHead :: Maybe (Str,Str) -> Bool -> EmitState -> EmitState
setLoopHead lh t (EmitState ls r nt nl mm ml sm sl slm sld cm cl _ (LoopInfo enable _ tags mem) slots ssa lbl fc) =
  EmitState ls r nt nl mm ml sm sl slm sld cm cl t (LoopInfo enable lh tags mem) slots ssa lbl fc

-- Give ordinary arithmetic loops a width and interleave hint, never an
-- assertion of independence. LLVM still checks recurrences and legality.
-- Bound expansion by both code size and the number of scalar temporaries.
serialFactor :: [MStmt] -> Int
serialFactor body =
  let cost (SSet v rhs) =
        case rhs of
          RAtom _ -> 1
          RPrim p _ | elemStr p ["+","-","*","neg","==","/=","<","<=",">",">=",
                                  "fast.andI","fast.orI","fast.xorI","fast.selectInt",
                                  "fast.shlI","fast.shrI","fast.ashrI"] -> 1
          _ -> 100
      cost (SIf _ t e) = 1 + sum (map cost t) + sum (map cost e)
      cost (SReturn _) = 0
      cost SContinue = 0
      cost _ = 100
      size = sum (map cost body)
      pressure = length (collectLocals body)
  in if size > 40 || pressure > 32 then 0
     else if size <= 12 && pressure <= 10 then 4
     else if size <= 24 && pressure <= 18 then 2 else 1

beginLoop :: Str -> [MStmt] -> EmitState -> EmitState
beginLoop name body (EmitState ls r nt nl mm ml sm sl slm sld cm cl _ (LoopInfo enable _ tags mem) slots ssa lbl fc) =
  let factor = if enable then serialFactor body else 0
      info = if factor == 0 then LoopInfo enable (Just (name,"")) tags mem
             else LoopInfo enable (Just (name,strAppend ", !llvm.loop !" (showInt nl))) ((nl,factor):tags) mem
  in EmitState ls r nt nl mm ml sm sl slm sld cm cl False info slots ssa lbl fc

setSsa :: StrMap Str -> EmitState -> EmitState
setSsa ssa (EmitState ls r nt nl mm ml sm sl slm sld cm cl t lh slots _ lbl fc) =
  EmitState ls r nt nl mm ml sm sl slm sld cm cl t lh slots ssa lbl fc

setCurLbl :: Str -> EmitState -> EmitState
setCurLbl lbl (EmitState ls r nt nl mm ml sm sl slm sld cm cl t lh slots ssa _ fc) =
  EmitState ls r nt nl mm ml sm sl slm sld cm cl t lh slots ssa lbl fc

freshTmp :: EmitState -> (Str, EmitState)
freshTmp (EmitState ls r nt nl mm ml sm sl slm sld cm cl t lh slots ssa lbl fc) =
  (strAppend "%t" (showInt nt), EmitState ls r (nt + 1) nl mm ml sm sl slm sld cm cl t lh slots ssa lbl fc)

freshLabel :: Str -> EmitState -> (Str, EmitState)
freshLabel pfx (EmitState ls r nt nl mm ml sm sl slm sld cm cl t lh slots ssa lbl fc) =
  (strConcat [pfx, "_", showInt nl], EmitState ls r nt (nl + 1) mm ml sm sl slm sld cm cl t lh slots ssa lbl fc)

internMsg :: Str -> EmitState -> (Str, EmitState)
internMsg msg st@(EmitState ls r nt nl mm ml sm sl slm sld cm cl t lh slots ssa lbl fc) =
  case smLookup msg mm of
    Just sym -> (sym, st)
    Nothing ->
      let idx = length ml
          sym = strAppend "@.msg" (showInt idx)
      in (sym, EmitState ls r nt nl (smInsert msg sym mm) (snoc ml (msg, sym)) sm sl slm sld cm cl t lh slots ssa lbl fc)

internStrLit :: Str -> EmitState -> ((Str, Int), EmitState)
internStrLit s st@(EmitState ls r nt nl mm ml sm sl slm sld cm cl t lh slots ssa lbl fc) =
  if strNull s then (("@.empty_str", 0), st)
  else case smLookup s sm of
         Just res -> (res, st)
         Nothing ->
           let idx = length sl
               sym = strAppend "@.str" (showInt idx)
               len = strLen s
               val = (sym, len)
           in (val, EmitState ls r nt nl mm ml (smInsert s val sm) (snoc sl (s, val)) slm sld cm cl t lh slots ssa lbl fc)

internStrList :: Str -> EmitState -> ((Str, Int), EmitState)
internStrList s st@(EmitState ls r nt nl mm ml sm sl slm sld cm cl t lh slots ssa lbl fc) =
  case smLookup s slm of
    Just res -> (res, st)
    Nothing ->
      let idx = length sld
          sym = strAppend "@.strlist" (showInt idx)
          len = length (utf8CodePoints s)
          val = (sym, len)
      in (val, EmitState ls r nt nl mm ml sm sl (smInsert s val slm) (snoc sld (s, val)) cm cl t lh slots ssa lbl fc)

internConstCell :: Int -> Int -> EmitState -> (Str, EmitState)
internConstCell layIdx tag st@(EmitState ls r nt nl mm ml sm sl slm sld cm cl t lh slots ssa lbl fc) =
  let key = strConcat [showInt layIdx, "#", showInt tag]
  in case smLookup key cm of
       Just sym -> (sym, st)
       Nothing ->
         let sym = strConcat ["@.cell_L", showInt layIdx, "_", showInt tag]
         in (sym, EmitState ls r nt nl mm ml sm sl slm sld (smInsert key sym cm) (snoc cl (layIdx, tag, sym)) t lh slots ssa lbl fc)

-- =========================================================================
-- Type & Escaping Helpers
-- =========================================================================

llTy :: MTy -> Str
llTy MAtomic   = "ptr"
llTy MWide     = "i128"
llTy MInt      = "i64"
llTy (MFloat F32) = "float"
llTy (MFloat F64) = "double"
llTy MBool     = "i1"
llTy MUnit     = "i8"
llTy MStr      = "{ ptr, i64 }"
llTy (MData i) = strAppend "%L" (showInt i)
llTy (MList _) = "%fast.list"
llTy (MBox _)  = "ptr"
llTy (MRef _)  = "ptr"

llZeroScalarVal :: MTy -> Str
llZeroScalarVal MAtomic     = "null"
llZeroScalarVal MWide       = "0"
llZeroScalarVal MInt        = "0"
llZeroScalarVal (MFloat _)  = "0.0"
llZeroScalarVal MBool       = "false"
llZeroScalarVal MUnit       = "0"
llZeroScalarVal MStr        = "zeroinitializer"
llZeroScalarVal (MList _)   = "zeroinitializer"
llZeroScalarVal (MBox _)    = "null"
llZeroScalarVal (MRef _)    = "null"
llZeroScalarVal (MData _)   = "zeroinitializer"

llZeroVal :: MTy -> Str
llZeroVal ty = strConcat [llTy ty, " ", llZeroScalarVal ty]

hexDigitChar :: Int -> Char
hexDigitChar d =
  if d < 10 then chr (ord '0' + d) else chr (ord 'A' + (d - 10))

llEscape :: Str -> (Int, Str)
llEscape s =
  let n = strLen s
      go i acc =
        if i >= n
        then (n + 1, strFromChars (reverse ('0' : '0' : '\\' : acc)))
        else
          let ch = strAt s i
              b  = ord ch
          in if b >= 32 && b <= 126 && b /= 34 && b /= 92
             then go (i + 1) (ch : acc)
             else
               let hi = hexDigitChar ((b `quot` 16) `rem` 16)
                   lo = hexDigitChar (b `rem` 16)
               in go (i + 1) (lo : hi : '\\' : acc)
  in go 0 []

returnByVal :: [Layout] -> MTy -> Bool
returnByVal ls ty = isScalarMTy ty || mtySize ls ty <= 16

callCcStr :: StrMap () -> Str -> Str
callCcStr fc callee = if smMember callee fc then "fastcc " else ""

varPtr :: MVar -> Str
varPtr v = strAppend "%slot_" (sanitizeId (mvName v))

varPtrRef :: [Layout] -> MVar -> Str
varPtrRef ls v =
  case mvSt v of
    SParamRef ->
      if passByVal ls (mvTy v) then strAppend "%slot_" (sanitizeId (mvName v))
      else strAppend "%p_" (sanitizeId (mvName v))
    _ -> strAppend "%slot_" (sanitizeId (mvName v))

paramArg :: [Layout] -> MVar -> Str
paramArg ls p =
  case mvSt p of
    SParamRef ->
      if passByVal ls (mvTy p) then strConcat [llTy (mvTy p), " %p_", sanitizeId (mvName p)]
      else strAppend "ptr %p_" (sanitizeId (mvName p))
    SParamVal -> strConcat [llTy (mvTy p), " %p_", sanitizeId (mvName p)]
    _         -> die (strAppend "internal error: non-param in mfParams: " (mvName p))

conStructTy :: [Layout] -> Int -> Int -> Str
conStructTy layouts layIdx tag =
  let ly = nth layouts layIdx
  in if layoutIsUnion ly then strConcat ["%L", showInt layIdx, ".c", showInt tag]
     else strAppend "%L" (showInt layIdx)

fieldGepIdx :: [Layout] -> Int -> Int -> Int -> Int
fieldGepIdx layouts layIdx _ fIdx =
  if layoutHasTag (nth layouts layIdx) then 1 + fIdx else fIdx

emitLn :: Int -> Str -> IO ()
emitLn fd s = do
  hPutStr fd "  "
  hPutStrLn fd s

emitLbl :: Int -> Str -> EmitState -> IO EmitState
emitLbl fd lbl st = do
  hPutStrLn fd (strAppend lbl ":")
  return (setCurLbl lbl st)

isSlotVar :: EmitState -> MVar -> Bool
isSlotVar st v = not (isScalarMTy (mvTy v)) || smMember (mvName v) (esSlots st)

bindVal :: Int -> MVar -> Str -> EmitState -> IO EmitState
bindVal fd dst val st =
  if isSlotVar st dst then do
    emitLn fd (strConcat ["store ", llTy (mvTy dst), " ", val, ", ptr ", varPtr dst])
    return st
  else return (setSsa (smInsert (mvName dst) val (esSsa st)) st)

bindUnit :: Int -> MVar -> EmitState -> IO EmitState
bindUnit fd dst st = bindVal fd dst "0" st

-- =========================================================================
-- Top-Level Module Emission
-- =========================================================================

ffiLlTy :: Str -> Str
ffiLlTy d =
  if strEq d "i8s" || strEq d "i8u" || strEq d "bool" then "i8"
  else if strEq d "i16s" || strEq d "i16u" then "i16"
  else if strEq d "i32s" || strEq d "i32u" then "i32"
  else if strEq d "f32" then "float"
  else if strEq d "f64" then "double"
  else if strEq d "ptr" then "ptr"
  else if strEq d "void" then "void"
  else "i64"

-- The native C ABI extends narrow integers on x86-64 SysV and Darwin,
-- including Apple Silicon. Win64 and non-Apple AArch64 do not require it.
-- Keep the attributes off ordinary MIR operations and internal fastcc calls.
ffiHostPlatform :: World -> Int
ffiHostPlatform = _primitive "fast.hostPlatform"

ffiExtendsNarrow :: IO Bool
ffiExtendsNarrow = do
  host <- IO ffiHostPlatform
  return (host == 0 || host == 1)

ffiExtAttr :: Bool -> Str -> Str
ffiExtAttr extend d =
  if not extend then ""
  else if strEq d "i8s" || strEq d "i16s" then "signext"
  else if strEq d "i8u" || strEq d "i16u" || strEq d "bool" then "zeroext"
  else ""

ffiParam :: Bool -> Str -> Str
ffiParam extend d =
  let attr = ffiExtAttr extend d
  in if strNull attr then ffiLlTy d else strConcat [ffiLlTy d, " ", attr]

ffiReturn :: Bool -> Str -> Str
ffiReturn extend d =
  let attr = ffiExtAttr extend d
  in if strNull attr then ffiLlTy d else strConcat [attr, " ", ffiLlTy d]

splitFfiSep :: Char -> Str -> [Str]
splitFfiSep sep s =
  let n = strLen s
      go i start acc =
        if i >= n then reverse (strSlice s start (n - start) : acc)
        else if strAt s i == sep then go (i + 1) (i + 1) (strSlice s start (i - start) : acc)
        else go (i + 1) start acc
  in if n == 0 then [] else go 0 0 []

-- Collect optional runtime dependencies and foreign symbols in one MIR
-- walk. Primitive names contain a dot and cannot collide with C identifiers.
collectDecls :: Bool -> [MFun] -> [FExport] -> ([Str], [Str], StrMap ())
collectDecls extend funs exports =
  let expSet = foldl (\m (FExport cname _ _ _ _) -> smInsert cname () m) smEmpty exports
      addStmts (fSeen, fAcc, gSeen, gAcc) [] = (fSeen, fAcc, gSeen, gAcc)
      addStmts st (s:ss) = addStmts (addStmt st s) ss
      addStmt st@(fSeen, fAcc, gSeen, gAcc) s =
        case s of
          SSet _ (RPrim p _) ->
            if isAtomicPrim p || strEq p "fast.binaryRead" || strEq p "fast.binaryWrite" || strEq p "fast.mediaInto" ||
               strEq p "fast.base64" || strEq p "fast.mediaKernel" || strEq p "fast.matmulF64" || strEq p "fast.schurF64" || strEq p "fast.sparseF64" || strEq p "fast.jacobiF64" || strEq p "fast.jsonColumns" ||
               strEq p "fast.sha2Str" || strEq p "fast.sha2Chunks" || strEq p "fast.sha2Bytes" ||
               strEq p "fast.copyPtrToStr" || strEq p "fast.fileView" || strEq p "fast.fileWindow" || strEq p "fast.mask32" ||
               strEq p "fast.ctpop" || strEq p "fast.cttz" || strEq p "fast.ctlz" then
              (smInsert p () fSeen, fAcc, gSeen, gAcc)
            else if strStartsWith "ffi.call:" p then
              case splitFfiSep ':' (strDrop 9 p) of
                [cname, retD, argsD] ->
                  if smMember cname fSeen || smMember cname expSet then st
                  else
                    let argDs = if strNull argsD then [] else splitFfiSep ',' argsD
                        decl = strConcat ["declare ", ffiReturn extend retD, " @", cname, "(", strJoin ", " (map (ffiParam extend) argDs), ")"]
                    in (smInsert cname () fSeen, decl : fAcc, gSeen, gAcc)
                _ -> st
            else if strStartsWith "ffi.addr:" p then
              let sym = strDrop 9 p
              in if smMember sym gSeen then st
                 else (fSeen, fAcc, smInsert sym () gSeen, sym : gAcc)
            else st
          SIf _ t e       -> addStmts (addStmts st t) e
          SSwitch _ as d  -> addStmts (foldl (\acc (_, bs) -> addStmts acc bs) st as) d
          SLoop bs        -> addStmts st bs
          SRegion _ _ bs  -> addStmts st bs
          _               -> st
      (fSeenAll, fRev, _, gSymsRev) = foldl (\st fn -> addStmts st (mfBody fn)) (smEmpty, [], smEmpty, []) funs
      gDecls = map (\sym -> strConcat ["@", sym, " = external global i8"])
                   (filter (\sym -> not (smMember sym fSeenAll) && not (smMember sym expSet)) (reverse gSymsRev))
  in (reverse fRev, gDecls, fSeenAll)

emitForeignExport :: Int -> Bool -> StrMap () -> FExport -> IO ()
emitForeignExport fd extend fastCc (FExport cname hsFn retD argDs isIO) = do
  let cParams = map (\(i, d) -> strConcat [ffiParam extend d, " %ca", showInt i]) (zipIdx argDs)
      llRet = ffiLlTy retD
  hPutStrLn fd ""
  hPutStrLn fd (strConcat ["define ", ffiReturn extend retD, " @", cname, "(", strJoin ", " cParams, ") {"])
  hPutStrLn fd "entry:"
  let convArg (i, d) =
        let ca = strAppend "%ca" (showInt i)
            ha = strAppend "%ha" (showInt i)
        in if strEq d "i8s" || strEq d "i16s" || strEq d "i32s" then
             (Just (strConcat [ha, " = sext ", ffiLlTy d, " ", ca, " to i64"]), strAppend "i64 " ha)
           else if strEq d "i8u" || strEq d "i16u" || strEq d "i32u" then
             (Just (strConcat [ha, " = zext ", ffiLlTy d, " ", ca, " to i64"]), strAppend "i64 " ha)
           else if strEq d "bool" then
             (Just (strConcat [ha, " = icmp ne i8 ", ca, ", 0"]), strAppend "i1 " ha)
           else if strEq d "ptr" then
             (Just (strConcat [ha, " = ptrtoint ptr ", ca, " to i64"]), strAppend "i64 " ha)
           else if strEq d "f32" then (Nothing, strAppend "float " ca)
           else if strEq d "f64" then (Nothing, strAppend "double " ca)
           else (Nothing, strAppend "i64 " ca)
      convPairs = map convArg (zipIdx argDs)
  mapM_ (\(mi, _) -> case mi of { Just ins -> emitLn fd ins; Nothing -> return () }) convPairs
  let hsArgs = map snd convPairs ++ (if isIO then ["i8 0"] else [])
      hsRetLl =
        if strEq retD "f32" then "float"
        else if strEq retD "f64" then "double"
        else if strEq retD "bool" then "i1"
        else if strEq retD "void" then "i8"
        else "i64"
  emitLn fd (strConcat ["%hr = call ", callCcStr fastCc hsFn, hsRetLl, " @", hsFn, "(", strJoin ", " hsArgs, ")"])
  if strEq retD "void" then emitLn fd "ret void"
  else if strEq retD "i8s" || strEq retD "i8u" || strEq retD "i16s" || strEq retD "i16u" || strEq retD "i32s" || strEq retD "i32u" then do
    emitLn fd (strConcat ["%cr = trunc i64 %hr to ", llRet])
    emitLn fd (strConcat ["ret ", llRet, " %cr"])
  else if strEq retD "bool" then do
    emitLn fd "%cr = zext i1 %hr to i8"
    emitLn fd "ret i8 %cr"
  else if strEq retD "ptr" then do
    emitLn fd "%cr = inttoptr i64 %hr to ptr"
    emitLn fd "ret ptr %cr"
  else emitLn fd (strConcat ["ret ", llRet, " %hr"])
  hPutStrLn fd "}"

-- Compute SCCs after MIR optimization. A tail loop is not a call, and
-- the parallel scheduler enters its worker through a separate ABI.
callComponents :: [MFun] -> (StrMap Int,[MFun])
callComponents funs =
  let rows = zipIdx funs
      names = imFromList (map (\(i,f) -> (i,mfName f)) rows)
      indices = smFromList (map (\(i,f) -> (mfName f,i)) rows)
      edges acc stmt = case stmt of
        SSet _ (RCall name _) -> case smLookup name indices of
          Just i -> i:acc
          Nothing -> die (strAppend "internal error: missing direct call target " name)
        SIf _ t e -> foldl edges (foldl edges acc t) e
        SSwitch _ as d -> foldl (\m (_,bs) -> foldl edges m bs) (foldl edges acc d) as
        SLoop bs -> foldl edges acc bs
        SRegion _ _ bs -> foldl edges acc bs
        _ -> acc
      graph = map (\(i,f) -> (i,foldl edges [] (mfBody f))) rows
      member k m i = case imLookup i names of
        Just name -> smInsert name k m
        Nothing -> die "internal error: missing recursion group member"
      add m (_,AcyclicSCC _) = m
      add m (k,CyclicSCC is) = foldl (member k) m is
      parts = stronglyConnCompInt (length funs) graph
      functions = imFromList rows
      acyclic i = case imLookup i functions of
        Just f -> f
        _ -> die "internal error: missing call graph member"
  in (foldl add smEmpty (zipIdx parts),[acyclic i | AcyclicSCC i <- parts])

-- Return the reachable foreign calls for platform and optional library linking.
emitLLVMToFile :: [Str] -> Int -> Int -> Int -> Str -> Str -> MProg -> IO (StrMap ())
emitLLVMToFile passes limit depth width rtDir path prog = do
  fd <- openOut path
  calls <- emitLLVMToFd passes limit depth width rtDir fd prog
  hClose fd
  return calls

emitLLVMToFd :: [Str] -> Int -> Int -> Int -> Str -> Int -> MProg -> IO (StrMap ())
emitLLVMToFd passes limit depth width rtDir fd (MProg layouts funs mainFn exports) = do
  emitHeader fd
  when (elemStr "regions" passes) $ hPutStrLn fd "declare void @fast_rt_region_check(i64)"
  extend <- ffiExtendsNarrow
  let (ffiFunDecls, ffiGlobDecls, calls) = collectDecls extend funs exports
  when (smMember "fast.binaryRead" calls) $ hPutStrLn fd "declare i64 @fast_rt_binary_read(ptr, i64, i64, i64)"
  when (smMember "fast.binaryWrite" calls) $ hPutStrLn fd "declare void @fast_rt_binary_write(ptr, i64, i64, i64, i64)"
  when (smMember "fast.atomic.new" calls) $ hPutStrLn fd "declare ptr @fast_rt_atomic_new(i64, i64)"
  when (any (\op -> smMember (strAppend "fast.atomic." op) calls) atomicAccesses) $ emitAtomicAt fd
  when (smMember "fast.base64" calls) $ hPutStrLn fd "declare void @fast_rt_base64(ptr, i64, ptr, i64)"
  when (smMember "fast.sparseF64" calls) $ hPutStrLn fd "declare void @fast_rt_sparse_f64(ptr, i64, i64, i64, i64, ptr, i64, ptr, i64, ptr, i64, ptr, i64)"
  when (smMember "fast.schurF64" calls) $ hPutStrLn fd "declare void @fast_rt_schur_f64(ptr, i64, i64, i64, i64, ptr, i64)"
  when (smMember "fast.jacobiF64" calls) $ hPutStrLn fd "declare void @fast_rt_jacobi_f64(ptr, i64, i64, i64, i64, ptr, i64)"
  when (smMember "fast.mediaKernel" calls) $ hPutStrLn fd "declare void @fast_rt_media_kernel(ptr, i64, ptr, i64, ptr, i64)"
  when (smMember "fast.mediaInto" calls) $ hPutStrLn fd "declare i64 @fast_rt_media_into(i64, ptr, i64, ptr, i64, ptr, i64)"
  when (smMember "fast.matmulF64" calls) $ hPutStrLn fd "declare void @fast_rt_matmul_f64(ptr, i64, i64, i64, i64, ptr, i64, ptr, i64)"
  when (smMember "fast.jsonColumns" calls) $ hPutStrLn fd "declare void @fast_rt_json_columns(ptr, ptr, i64, ptr, i64, ptr, i64)"
  when (smMember "fast.sha2Str" calls) $ hPutStrLn fd "declare void @fast_rt_sha2_str(ptr, i64, ptr, i64)"
  when (smMember "fast.sha2Chunks" calls) $ hPutStrLn fd "declare void @fast_rt_sha2_chunks(ptr, i64, ptr, i64)"
  when (smMember "fast.sha2Bytes" calls) $ hPutStrLn fd "declare void @fast_rt_sha2_bytes(ptr, i64, ptr, i64)"
  when (smMember "fast.copyPtrToStr" calls) $ hPutStrLn fd "declare void @fast_rt_copy_ptr_to_str(ptr, i64, i64)"
  when (smMember "fast.ctpop" calls) $ hPutStrLn fd "declare i64 @llvm.ctpop.i64(i64)"
  when (smMember "fast.cttz" calls) $ hPutStrLn fd "declare i64 @llvm.cttz.i64(i64, i1 immarg)"
  when (smMember "fast.ctlz" calls) $ hPutStrLn fd "declare i64 @llvm.ctlz.i64(i64, i1 immarg)"
  when (smMember "fast.mask32" calls) $ emitByteMask fd
  when (smMember "fast.fileWindow" calls) $ hPutStrLn fd "declare void @fast_rt_file_window(ptr, ptr, i64)"
  when (smMember "fast.fileView" calls) $ hPutStrLn fd "declare void @fast_rt_file_view(ptr, ptr, i64)"
  mapM_ (hPutStrLn fd) ffiFunDecls
  mapM_ (hPutStrLn fd) ffiGlobDecls
  if any (\ly -> case listElement ly of { Just _ -> True; Nothing -> False }) layouts
    then readFile (pathJoin rtDir "list.ll") >>= hPutStr fd
    else return ()
  mapM_ (\(i, ly) -> hPutStrLn fd (emitLayoutDef passes layouts i ly)) (zipIdx layouts)
  hPutStrLn fd ""
  let fastCc = foldl (\m fn -> if not (null (mfParams fn)) then smInsert (mfName fn) () m else m) smEmpty funs
      memory = initMemory passes limit layouts funs
      info = LoopInfo (width > 0 && elemStr "loops" passes) Nothing [] memory
      demand = elemStr "demand" passes
      (cyclic,ordered) = if depth == 0 && not demand then (smEmpty,[]) else callComponents funs
      groups = if depth == 0 then smEmpty else cyclic
      sites = parallelSites funs
      public = mainFn : ([g | FExport _ g _ _ _ <- exports] ++ map snd sites)
      buffers = if demand then returnBuffers layouts memory public ordered else smEmpty
      rows = if elemStr "bounds" passes
             then smFromList [(mfName f, order) | f <- funs, Just order <- [rowOrder f]]
             else smEmpty
      panels = if smSize rows == 0 then smEmpty
               else smFromList [(mfName f, order) | f <- funs, Just order <- [panelOrder rows f]]
      plan = CallPlan fastCc depth groups (-1) (rows,panels) buffers Observer smEmpty
      st0 = EmitState layouts MUnit 0 0 smEmpty [] smEmpty [] smEmpty [] smEmpty [] False info smEmpty smEmpty "entry" plan
  when (smSize groups > 0) $ hPutStrLn fd (emitBytesDef "@.rec.limit" "recursion limit exceeded")
  -- KUDA's CPU matrix kernel also uses the scoped worker pool.
  let needsPool = not (null sites) || smMember "fast_kuda_begin" calls
  when (any (\(mode, _) -> parReadsWindows mode) sites) $
    hPutStrLn fd "declare ptr @fast_rt_window_data(ptr, i64, ptr, i64)"
  when needsPool $ hPutStrLn fd "declare void @fast_rt_parallel_shutdown()"
  when (not (null sites)) $ do
    mapM_ (hPutStrLn fd)
      [ "declare void @fast_rt_parallel(i64, i64, ptr, ptr, ptr, i64)"
      , "declare i64 @fast_rt_plan_workers(i64, i64, i64)"
      , "declare ptr @fast_rt_select(ptr, ptr, ptr)"
      , "declare i64 @fast_rt_sum(i64, i64, ptr, ptr)"
      , "declare i64 @fast_rt_series(i64, i64, ptr, ptr)"
      , "declare i64 @fast_rt_quadratic(i64, i64, i64, i64)"
      , "declare i64 @fast_rt_quartic(i64, i64, i64, i64, i64, i64)"
      , "declare i64 @llvm.vector.reduce.add.v2i64(<2 x i64>)"
      , "declare i64 @llvm.vector.reduce.add.v4i64(<4 x i64>)"
      , "declare i64 @llvm.vector.reduce.add.v8i64(<8 x i64>)"
      , "declare i64 @fast_rt_channel_send(i64)"
      , "declare i64 @fast_rt_channel_batch(i64, i64, i64, i64, i64)"
      , "declare i64 @fast_rt_channel_lane(i64)"
      , "declare i64 @fast_rt_channel_receive()"
      , "declare i64 @fast_rt_channel_received()"
      ]
    let workers = smFromList (map (\f -> (mfName f, f)) funs)
    mapM_ (emitParallel fd width layouts workers) sites
  st1 <- emitAllFuns passes fd funs st0
  let EmitState _ _ _ _ _ msgList _ strList _ strListDefs _ cellList _ (LoopInfo _ _ tags _) _ _ _ _ = st1
      hint (id,factor) = hPutStrLn fd (strConcat ["!",showInt id," = distinct !{!",showInt id,
        ", !{!\"llvm.loop.vectorize.width\", i32 2}, !{!\"llvm.loop.interleave.count\", i32 ",showInt factor,"}}"])
  mapM_ hint tags
  mapM_ (\(msg, sym) -> hPutStrLn fd (emitBytesDef sym msg)) msgList
  mapM_ (\(s, (sym, _)) -> if not (strEq sym "@.empty_str") then hPutStrLn fd (emitBytesDef sym s) else return ()) strList
  mapM_ (\(s, (sym, _)) -> hPutStrLn fd (emitStrListDef sym s)) strListDefs
  mapM_ (\(_, tag, sym) -> hPutStrLn fd (emitConstCellDef tag sym)) cellList
  mapM_ (emitForeignExport fd extend fastCc) exports
  hPutStrLn fd ""
  hPutStrLn fd "define i32 @fast_main(i32 %argc, ptr %argv) {"
  hPutStrLn fd "entry:"
  hPutStrLn fd "  call void @fast_rt_init(i32 %argc, ptr %argv)"
  hPutStrLn fd (strConcat ["  %_main_res = call ", callCcStr fastCc mainFn, "i8 @", mainFn, "(i8 0)"])
  when needsPool $ emitLn fd "call void @fast_rt_parallel_shutdown()"
  hPutStrLn fd "  call void @fast_rt_flush()"
  hPutStrLn fd "  ret i32 0"
  hPutStrLn fd "}"
  return calls

-- The caller owns one packed result allocation. A separate entry block
-- bounds the lifetime of the capture record even inside a tail loop. The
-- C scheduler calls once per range, the inner loop uses direct fastcc.
-- A width of 1 requests runtime selection. Width 0 keeps the scalar
-- reference path, including the same worker checks and scope lifetime.
emitParallel :: Int -> Int -> [Layout] -> StrMap MFun -> (ParMode, Str) -> IO ()
emitParallel fd width ls workers (mode, name) = do
  let fn = case smLookup name workers of
             Just f -> f
             Nothing -> die "missing parallel worker"
      ret = mfRet fn
      ty = llTy ret
      input = mvTy (head (mfParams fn))
      it = llTy input
      mapped = parReadsList mode
      reduce = parReduces mode
      channel = case mode of { ParChannel -> True; _ -> False }
      capTy p = if passByVal ls (mvTy p) then llTy (mvTy p) else "ptr"
      windows = parReadsWindows mode
      caps = zipIdx (map capTy (drop (if windows then 2 else 1) (mfParams fn)))
      ctxFields = map snd caps ++ (if mapped then ["ptr","i1"] else [])
      ctx = strConcat ["{ ", strJoin ", " ctxFields, " }"]
      args = map (\(i, t) -> strConcat [t, " %cap", showInt i]) caps
      emit pieces = emitLn fd (strConcat pieces)
      field i = emit ["%field",showInt i," = getelementptr inbounds ",ctx,", ptr %ctx, i32 0, i32 ",showInt i]
      save i t v = do
        field i
        emit ["store ",t," ",v,", ptr %field",showInt i]
      load i t v = do
        field i
        emit [v," = load ",t,", ptr %field",showInt i]
      meta = length caps
      scalarCall arg = strJoin ", " (arg : args)
      launchRet = if reduce then "i64" else "%fast.list"
      source = if mapped then "%fast.list %source" else "i64 %count"
      range = strAppend "@range." name
      -- Only the range-indexed case has a known progression. For a
      -- borrowed array, the values themselves must always be loaded.
      body = if width == 0 || channel || windows then fn else arithmeticBody workers fn
      plan2 = if width == 0 || channel || windows then ScalarOnly else vectorPlan body ty 2
      degree = case (mode,plan2) of
                 (ParRangeSum, PackedPlan _ _ d) -> d
                 _ -> 5
      poly = degree <= 4
      multi = width == 1 && not channel && not poly && not windows
      cost = if width == 0 || channel || windows || poly then 0
             else case plan2 of
                    PackedPlan ops _ _ -> 1 + length ops
                    ScalarOnly -> 0
      participants = if cost > 0 then "%planned" else "%workers"
      entry = if multi then "%target" else range
  hPutStrLn fd (strConcat ["define internal fastcc ",launchRet," @launch.",name,"(",
                           strJoin ", " ("i64 %workers" : source : args), ") nounwind {"])
  hPutStrLn fd "entry:"
  emit ["%ctx = alloca ",ctx]
  mapM_ (\(i,t) -> save i t (strAppend "%cap" (showInt i))) caps
  when mapped $ do
    emit ["%xs.in = call %fast.list @fh_parallel_pack(%fast.list %source, i64 ",llvmStride it,")"]
    emit ["%address = extractvalue %fast.list %xs.in, 0"]
    emit ["%span = extractvalue %fast.list %xs.in, 1"]
    emit ["%signed = ashr i64 %span, 1"]
    emit ["%reverse = icmp slt i64 %signed, 0"]
    emit ["%positive = sub i64 0, %signed"]
    emit ["%count = select i1 %reverse, i64 %positive, i64 %signed"]
    save meta "ptr" "%address"
    save (meta+1) "i1" "%reverse"
  when multi $ emit ["%target = call ptr @fast_rt_select(ptr ",range,", ptr ",range,".v3, ptr ",range,".v4)"]
  when (cost > 0) $ emit ["%planned = call i64 @fast_rt_plan_workers(i64 %workers, i64 %count, i64 ",showInt cost,")"]
  if reduce then do
    let sink = if poly then "@fast_rt_series" else "@fast_rt_sum"
    emit ["%sum = call i64 ",sink,"(i64 ",participants,", i64 %count, ptr ",entry,", ptr %ctx)"]
    emit ["ret i64 %sum"]
  else do
    emit ["%xs = call %fast.list @fh_list_alloc(i64 %count, i64 ",llvmStride ty,")"]
    emit ["%out = extractvalue %fast.list %xs, 0"]
    emit ["call void @fast_rt_parallel(i64 ",participants,", i64 %count, ptr ",entry,
          ", ptr %ctx, ptr %out, i64 ",if channel then "1" else "0",")"]
    emit ["ret %fast.list %xs"]
  hPutStrLn fd "}"
  let kernel (suffix, lanes, attrs) = do
        hPutStrLn fd (strConcat ["define internal void ",range,suffix,
            "(ptr readonly %ctx, ptr noalias %out, i64 %lo, i64 %hi) nounwind ",attrs,"{"])
        hPutStrLn fd "entry:"
        mapM_ (\(i,t) -> load i t (strAppend "%cap" (showInt i))) caps
        when mapped $ do
          load meta "ptr" "%base"
          load (meta+1) "i1" "%backward"
        when windows $ emit ["%scratch = alloca [", showInt windowScratchBytes, " x i8], align 64"]
        when reduce $ emit ["%partial = load i64, ptr %out, align 8"]
        if poly then do
          let sample i = do
                let n = showInt i
                emit ["%x",n," = add i64 %lo, ",n]
                emit ["%p",n," = call fastcc i64 @",name,"(",scalarCall (strAppend "i64 %x" n),")"]
          mapM_ sample (if degree <= 2 then [0,1,2] else [0,1,2,3,4])
          emit ["%n = sub i64 %hi, %lo"]
          if degree <= 2 then
            emit ["%total = call i64 @fast_rt_quadratic(i64 %n, i64 %p0, i64 %p1, i64 %p2)"]
          else
            emit ["%total = call i64 @fast_rt_quartic(i64 %n, i64 %p0, i64 %p1, i64 %p2, i64 %p3, i64 %p4)"]
          emit ["%sum = add i64 %total, %partial"]
          emit ["store i64 %sum, ptr %out, align 8"]
          emit ["ret void"]
        else do
          let width1 = if strEq ty "float" then lanes * 2 else lanes
              plan = if channel || windows then ScalarOnly else vectorPlan body ty width1
              vec = case plan of { ScalarOnly -> False; _ -> True }
              prior = if vec then "%tail" else "%entry"
              first = if vec then "%vend" else "%lo"
              initial = if vec then "%initial" else "%partial"
          case plan of
            PackedPlan ops value _ -> vectorLoop fd ty width1 mapped reduce meta ops value
            ScalarOnly -> emit ["br label %loop"]
          hPutStrLn fd "loop:"
          emit ["%i = phi i64 [ ",first,", ",prior," ], [ %next, %loop ]"]
          when reduce $ emit ["%acc = phi i64 [ ",initial,", ",prior," ], [ %added, %loop ]"]
          when mapped $ do
            emit ["%ni = sub i64 0, %i"]
            emit ["%pos = select i1 %backward, i64 %ni, i64 %i"]
            emit ["%elem = getelementptr inbounds ",it,", ptr %base, i64 %pos"]
            when (passByVal ls input) $ emit ["%item = load ",it,", ptr %elem", wideAlign input]
          when windows $ do
            emit ["%p = extractvalue { ptr, i64 } %item, 0"]
            emit ["%len = extractvalue { ptr, i64 } %item, 1"]
            emit ["%data = call ptr @fast_rt_window_data(ptr %p, i64 %len, ptr %scratch, i64 ", showInt windowScratchBytes, ")"]
            emit ["%window = insertvalue { ptr, i64 } %item, ptr %data, 0"]
          when (not reduce) $ emit ["%slot = getelementptr inbounds ",ty,", ptr %out, i64 %i"]
          let arg = if windows then "{ ptr, i64 } %window, i64 %i"
                    else if not mapped then "i64 %i"
                    else if passByVal ls input then strAppend it " %item" else "ptr %elem"
          if returnByVal ls ret then do
            emit ["%value = call fastcc ",ty," @",name,"(",scalarCall arg,")"]
            if reduce then emit ["%added = add i64 %acc, %value"]
            else emit ["store ",ty," %value, ptr %slot", wideAlign ret]
          else emit ["call fastcc void @",name,"(ptr %slot, ",scalarCall arg,")"]
          emit ["%next = add nuw nsw i64 %i, 1"]
          emit ["%done = icmp eq i64 %next, %hi"]
          emit ["br i1 %done, label %exit, label %loop"]
          hPutStrLn fd "exit:"
          when reduce $ do
            when vec $ emit ["%result = phi i64 [ %initial, %tail ], [ %added, %loop ]"]
            emit ["store i64 ",if vec then "%result" else "%added",", ptr %out, align 8"]
          emit ["ret void"]
        hPutStrLn fd "}"
  kernel ("", if multi then 2 else width, "")
  when multi $ do
    kernel (".v3",4,"\"target-features\"=\"+avx2\" ")
    kernel (".v4",8,"\"target-features\"=\"+avx2,+avx512f,+avx512dq,+avx512bw,+avx512vl,+avx512cd\" ")

-- Generic LLVM vectors keep this available on baseline targets as well
-- as AVX2. The unsigned offset check rejects negative offsets, and the
-- length check also rejects the negative sentinel used by some IO calls.
emitByteMask :: Int -> IO ()
emitByteMask fd =
  mapM_ (hPutStrLn fd)
    [ "@.maskBounds = private constant [28 x i8] c\"mask32: index out of bounds\\00\""
    , "define internal i64 @fh_mask32(ptr %s, i64 %n, i64 %i, i64 %value, i64 %mask) alwaysinline {"
    , "  %short = icmp slt i64 %n, 32"
    , "  %limit = sub i64 %n, 32"
    , "  %past = icmp ugt i64 %i, %limit"
    , "  %bad = or i1 %short, %past"
    , "  br i1 %bad, label %trap, label %ok"
    , "trap:"
    , "  call void @fast_rt_panic(ptr @.maskBounds)"
    , "  unreachable"
    , "ok:"
    , "  %p = getelementptr inbounds i8, ptr %s, i64 %i"
    , "  %bytes = load <32 x i8>, ptr %p, align 1"
    , "  %v = trunc i64 %value to i8"
    , "  %m = trunc i64 %mask to i8"
    , "  %v0 = insertelement <32 x i8> poison, i8 %v, i32 0"
    , "  %m0 = insertelement <32 x i8> poison, i8 %m, i32 0"
    , "  %values = shufflevector <32 x i8> %v0, <32 x i8> poison, <32 x i32> zeroinitializer"
    , "  %masks = shufflevector <32 x i8> %m0, <32 x i8> poison, <32 x i32> zeroinitializer"
    , "  %a = and <32 x i8> %bytes, %masks"
    , "  %b = and <32 x i8> %values, %masks"
    , "  %same = icmp eq <32 x i8> %a, %b"
    , "  %bits = bitcast <32 x i1> %same to i32"
    , "  %result = zext i32 %bits to i64"
    , "  ret i64 %result"
    , "}"
    ]

emitHeader :: Int -> IO ()
emitHeader fd =
  mapM_ (hPutStrLn fd)
    [ strConcat ["; Generated by FastHs v", fastHsVersion, " (self-hosted, strict, region-based, no-malloc, no-GC Haskell dialect)"]
    , "declare void @fast_rt_init(i32, ptr)"
    , "declare void @fast_rt_region_enter(i64)"
    , "declare void @fast_rt_region_exit()"
    , "declare ptr @fast_rt_alloc(i64) cold nounwind"
    , "@fast_rt_cur_ptr = external global ptr"
    , "@fast_rt_cur_end = external global ptr"
    , "define internal ptr @fh_alloc(i64 %size) alwaysinline {"
    , "  %p = load ptr, ptr @fast_rt_cur_ptr"
    , "  %end = load ptr, ptr @fast_rt_cur_end"
    , "  %neg = icmp slt i64 %size, 0"
    , "  %zero = icmp eq i64 %size, 0"
    , "  %sz0 = select i1 %zero, i64 8, i64 %size"
    , "  %sz1 = add i64 %sz0, 7"
    , "  %req = and i64 %sz1, -8"
    , "  %pi = ptrtoint ptr %p to i64"
    , "  %ei = ptrtoint ptr %end to i64"
    , "  %rem = sub i64 %ei, %pi"
    , "  %fit = icmp uge i64 %rem, %req"
    , "  %nonneg = xor i1 %neg, true"
    , "  %ok = and i1 %nonneg, %fit"
    , "  br i1 %ok, label %fast, label %slow"
    , "fast:"
    , "  %next = getelementptr inbounds i8, ptr %p, i64 %req"
    , "  store ptr %next, ptr @fast_rt_cur_ptr"
    , "  ret ptr %p"
    , "slow:"
    , "  %r = call ptr @fast_rt_alloc(i64 %size)"
    , "  ret ptr %r"
    , "}"
    , "declare void @fast_rt_print_int(i64)"
    , "declare i64 @fast_rt_read_int()"
    , "declare i64 @fast_rt_decimal_bits(i64, ptr, i64)"
    , "declare float @fast_rt_f32_parse(ptr, i64)"
    , "declare double @fast_rt_f64_parse(ptr, i64)"
    , "declare float @fast_rt_f32_read()"
    , "declare double @fast_rt_f64_read()"
    , "declare void @fast_rt_f32_print(float)"
    , "declare void @fast_rt_f64_print(double)"
    , "declare void @fast_rt_f32_show(ptr, float)"
    , "declare void @fast_rt_f64_show(ptr, double)"
    , "declare i64 @fast_rt_f32_truncate(float)"
    , "declare i64 @fast_rt_f64_truncate(double)"
    , "declare float @llvm.fabs.f32(float)"
    , "declare double @llvm.fabs.f64(double)"
    , "declare float @llvm.sqrt.f32(float)"
    , "declare double @llvm.sqrt.f64(double)"
    , "declare void @fast_rt_put_str(i64, ptr, i64)"
    , "declare void @fast_rt_put_int(i64, i64)"
    , "declare void @fast_rt_put_char(i64, i64)"
    , "declare void @fast_rt_flush()"
    , "declare i64 @fast_rt_open_out(ptr, i64)"
    , "declare i64 @fast_rt_open_mode(ptr, i64, i64)"
    , "declare void @fast_rt_close(i64)"
    , "declare void @fast_rt_h_flush(i64)"
    , "declare i64 @fast_rt_h_get_char(i64)"
    , "declare i64 @fast_rt_h_lookahead(i64)"
    , "declare void @fast_rt_h_get_line(ptr, i64)"
    , "declare void @fast_rt_h_get_contents(ptr, i64)"
    , "declare i8 @fast_rt_h_is_eof(i64)"
    , "declare i64 @fast_rt_h_seek(i64, i64, i64)"
    , "declare i64 @fast_rt_h_tell(i64)"
    , "declare i64 @fast_rt_h_file_size(i64)"
    , "declare i8 @fast_rt_h_is_seekable(i64)"
    , "declare i8 @fast_rt_h_is_open(i64)"
    , "declare i8 @fast_rt_h_is_readable(i64)"
    , "declare i8 @fast_rt_h_is_writable(i64)"
    , "declare void @fast_rt_h_set_buf(i64, i64, i64)"
    , "declare i64 @fast_rt_h_get_buf(i64)"
    , "declare i64 @fast_rt_get_errno()"
    , "declare void @fast_rt_set_errno(i64)"
    , "declare void @fast_rt_io_try_enter()"
    , "declare void @fast_rt_io_try_exit()"
    , "declare i8 @fast_rt_io_has_err()"
    , "@fast_rt_io_err_flag = external global i8"
    , "declare void @fast_rt_io_clear_err()"
    , "declare void @fast_rt_io_raise(i64, i64, ptr, i64, ptr, i64, ptr, i64)"
    , "declare i64 @fast_rt_io_err_kind()"
    , "declare i64 @fast_rt_io_err_handle()"
    , "declare void @fast_rt_io_err_loc(ptr)"
    , "declare void @fast_rt_io_err_msg(ptr)"
    , "declare void @fast_rt_io_err_file(ptr)"
    , "declare void @fast_rt_copy_mem(i64, i64, i64)"
    , "declare void @fast_rt_move_mem(i64, i64, i64)"
    , "declare void @fast_rt_fill_mem(i64, i64, i64)"
    , "declare i64 @fast_rt_cstr_len(i64)"
    , "declare i8 @fast_rt_file_exists(ptr, i64)"
    , "declare void @fast_rt_read_file(ptr, ptr, i64)"
    , "declare i64 @fast_rt_str_at(ptr, i64, i64)"
    , "declare void @fast_rt_str_slice(ptr, ptr, i64, i64, i64)"
    , "declare i8 @fast_rt_str_eq(ptr, i64, ptr, i64) nounwind willreturn memory(argmem: read)"
    , "declare i64 @fast_rt_str_cmp(ptr, i64, ptr, i64) nounwind willreturn memory(argmem: read)"
    , "declare void @fast_rt_str_append(ptr, ptr, i64, ptr, i64)"
    , "declare void @fast_rt_show_int(ptr, i64)"
    , "declare void @fast_rt_str_alloc(ptr, i64)"
    , "declare void @fast_rt_str_poke(ptr, i64, i64, i64)"
    , "declare void @fast_rt_str_copy(ptr, i64, i64, ptr, i64)"
    , "declare i64 @fast_rt_arg_count()"
    , "declare i64 @fast_rt_host_platform() nounwind willreturn memory(none)"
    , "declare void @fast_rt_arg_at(ptr, i64)"
    , "declare i8 @fast_rt_env_has(ptr, i64)"
    , "declare void @fast_rt_env_get(ptr, ptr, i64)"
    , "declare void @fast_rt_proc_reset()"
    , "declare void @fast_rt_proc_arg(ptr, i64)"
    , "declare i64 @fast_rt_proc_run()"
    , "declare void @fast_rt_exit(i64) noreturn cold nounwind"
    , "declare void @fast_rt_panic(ptr) noreturn cold nounwind"
    , "declare void @fast_rt_panic_str(ptr, i64) noreturn cold nounwind"
    , ""
    , "@.empty_str = private unnamed_addr constant [1 x i8] c\"\\00\""
    , ""
    ]

-- Regions and union payloads are eight-byte aligned. Use two words for
-- the storage layout only, and explicitly under-align scalar i128 accesses.
fieldType :: MTy -> Str
fieldType MWide = "[2 x i64]"
fieldType ty = llTy ty

wideAlign :: MTy -> Str
wideAlign MWide = ", align 8"
wideAlign _ = ""

emitLayoutDef :: [Str] -> [Layout] -> Int -> Layout -> Str
emitLayoutDef passes layouts idx ly@(Layout nm cons _) =
  case listElement ly of
    Just et ->
      strConcat ["%L", showInt idx, " = type { ", fieldType et, ", %fast.list } ; ", nm]
    Nothing ->
      if not (layoutHasTag ly) then
        let fs = case cons of { [(_, f)] -> f; _ -> [] }
            elems = if null fs then ["i8"] else map fieldType fs
        in strConcat ["%L", showInt idx, " = type { ", strJoin ", " elems, " } ; ", nm]
      else if not (layoutIsUnion ly) then
        let fs = concatMap snd cons
            elems = tagType passes ly : map fieldType fs
        in strConcat ["%L", showInt idx, " = type { ", strJoin ", " elems, " } ; ", nm]
      else
        let pbytes = layoutSize layouts idx - 8
            words  = quot (pbytes + 7) 8
            unionDef = strConcat ["%L", showInt idx, " = type { i64, [", showInt words, " x i64] } ; ", nm]
            conDefs = map (\(tag, fs) ->
                            strConcat ["%L", showInt idx, ".c", showInt tag, " = type { ",
                                       strJoin ", " ("i64" : map fieldType fs), " }"])
                          (layoutPayloadCons ly)
        in strJoin "\n" (unionDef : conDefs)

emitConstCellDef :: Int -> Str -> Str
emitConstCellDef tag sym =
  strConcat [sym, " = private constant { i64 } { i64 ", showInt tag, " }"]

emitStrListDef :: Str -> Str -> Str
emitStrListDef sym s =
  let cps = utf8CodePoints s
      n = length cps
  in strConcat [sym, " = private unnamed_addr constant [", showInt n, " x i64] [",
                strJoin ", " (map (\cp -> strAppend "i64 " (showInt cp)) cps), "]"]

emitBytesDef :: Str -> Str -> Str
emitBytesDef sym s =
  let (len, esc) = llEscape s
  in strConcat [sym, " = private unnamed_addr constant [", showInt len, " x i8] c\"", esc, "\""]

emitAllFuns :: [Str] -> Int -> [MFun] -> EmitState -> IO EmitState
emitAllFuns _ _ []     st = return st
emitAllFuns passes fd (f:fs) st = do
  st1 <- emitFun passes fd f st
  emitAllFuns passes fd fs st1

maxConcatArity :: [MStmt] -> Int
maxConcatArity ss0 =
  let goStmts m []     = m
      goStmts m (s:ss) = goStmts (go m s) ss
      go m (SSet _ (RPrim p ops)) | strEq p "fast.listConcatN" = max m (length ops)
      go m (SIf _ t e)        = goStmts (goStmts m t) e
      go m (SSwitch _ as d)   = goStmts (foldl (\acc (_, bs) -> goStmts acc bs) m as) d
      go m (SLoop ss)         = goStmts m ss
      go m (SRegion _ _ ss)   = goStmts m ss
      go m _                  = m
  in goStmts 0 ss0

isOutPtrPrim :: Str -> Bool
isOutPtrPrim p =
  strEq p "fast.listSnoc" || strEq p "fast.listConcat" || strEq p "fast.listConcatN" ||
  strEq p "fast.base64" || strEq p "fast.mediaKernel" || strEq p "fast.matmulF64" || strEq p "fast.schurF64" || strEq p "fast.sparseF64" || strEq p "fast.jacobiF64" || strEq p "fast.jsonColumns" ||
  strEq p "fast.sha2Str" || strEq p "fast.sha2Chunks" || strEq p "fast.sha2Bytes" ||
  strEq p "fast.strToChars" || strEq p "fast.strFromChars" ||
  strEq p "fast.strAppend" || strEq p "fast.showInt" || strEq p "fast.strAlloc" ||
  strEq p "fast.argAt" || strEq p "fast.hGetLine" || strEq p "fast.hGetContents" ||
  strEq p "fast.copyPtrToStr" || strEq p "fast.readFile" || strEq p "fast.fileView" || strEq p "fast.fileWindow" || strEq p "fast.envGet" ||
  strEq p "fast.ioErrLoc" || strEq p "fast.ioErrMsg" || strEq p "fast.ioErrFile" ||
  strEq p "fast.f32.show" || strEq p "fast.f64.show"

addOpReads :: Operand -> StrMap () -> StrMap ()
addOpReads (OVar v) m = smInsert (mvName v) () m
addOpReads _        m = m

addOpsReads :: [Operand] -> StrMap () -> StrMap ()
addOpsReads ops m = foldl (\acc op -> addOpReads op acc) m ops

-- A simple diamond whose two final definitions are the only writes
-- needs a phi, not a pair of stores and a reload. Restrict promotion to
-- non-addressable scalars at the function's outer level. In particular,
-- the slot convention for out parameters and loop latches is unchanged.
diamondResult :: [MStmt] -> [MStmt] -> Maybe MVar
diamondResult yes no =
  let lastSet [] = Nothing
      lastSet [SSet v rhs] =
        let scalar = case mvTy v of { MInt -> True; MWide -> True; MBool -> True; MFloat _ -> True; _ -> False }
            out = case rhs of { RPrim p _ -> isOutPtrPrim p; _ -> False }
        in if scalar && not out then Just v else Nothing
      lastSet (_:ss) = lastSet ss
  in case (lastSet yes, lastSet no) of
       (Just x, Just y) -> if mvarEq x y then Just x else Nothing
       _ -> Nothing

computeSlotSet :: [Str] -> [MVar] -> [MStmt] -> StrMap ()
computeSlotSet passes params body =
  let countDefs [] dc = dc
      countDefs (s:ss) dc =
        let bump nm m =
              case smLookup nm m of
                Just k  -> smInsert nm (k + 1) m
                Nothing -> smInsert nm 1 m
            dc1 = case s of
                    SSet dst _      -> bump (mvName dst) dc
                    SIf _ t e       -> countDefs e (countDefs t dc)
                    SSwitch _ as d  -> countDefs d (foldl (\a (_, bs) -> countDefs bs a) dc as)
                    SLoop bs        -> countDefs bs dc
                    SRegion _ _ bs  -> countDefs bs dc
                    _               -> dc
        in countDefs ss dc1
      defCounts = countDefs body smEmpty
      -- Any var assigned >1 times, or any param assigned >=1 times, needs a slot.
      slots0 = foldl (\m (nm, c) -> if c > 1 then smInsert nm () m else m) smEmpty (smToList defCounts)
      slots1 = foldl (\m p ->
                        if not (isScalarMTy (mvTy p)) || smMember (mvName p) defCounts
                        then smInsert (mvName p) () m
                        else m) slots0 params
      -- Single bottom-up O(n) pass: collects reads, writes, and marks escaping branch/out-ptr/non-scalar defs.
      markEscaping ws readsSet sl =
        foldl (\m nm -> if smMember nm readsSet then smInsert nm () m else m) sl ws
      prependAll [] ys     = ys
      prependAll (x:xs) ys = prependAll xs (x : ys)
      walkStmt afterReads s wsAcc sl =
        case s of
          SSet dst rhs ->
            let nm = mvName dst
                slA = if not (isScalarMTy (mvTy dst)) then smInsert nm () sl else sl
                slB = case rhs of
                        RPrim p ops | isOutPtrPrim p ->
                          let sl1 = smInsert nm () slA
                          in if strEq p "fast.listSnoc" then
                               case ops of { [_, OVar xs, _] -> smInsert (mvName xs) () sl1; _ -> sl1 }
                             else if strEq p "fast.listConcat" || strEq p "fast.strFromChars" then
                               case ops of { [OVar v] -> smInsert (mvName v) () sl1; _ -> sl1 }
                             else sl1
                        _ -> slA
            in (addOpsReads (rhsOperands rhs) afterReads, nm : wsAcc, slB)
          SIf c t e ->
            let (r1, wT, sl1) = walkSeq afterReads t [] sl
                (r2, wE, sl2) = walkSeq r1 e wT sl1
                sl3 = markEscaping wE afterReads sl2
            in (addOpReads c r2, prependAll wE wsAcc, sl3)
          SSwitch sc as d ->
            let (r1, wD, sl1) = walkSeq afterReads d [] sl
                (r2, wAll, sl2) = foldl (\(r, w, sAcc) (_, bs) -> walkSeq r bs w sAcc) (r1, wD, sl1) as
                sl3 = markEscaping wAll afterReads sl2
            in (addOpReads sc r2, prependAll wAll wsAcc, sl3)
          SLoop bs ->
            let (r1, wB, sl1) = walkSeq afterReads bs [] sl
                sl2 = markEscaping wB afterReads sl1
            in (r1, prependAll wB wsAcc, sl2)
          SRegion c _ bs ->
            let (r1, wB, sl1) = walkSeq afterReads bs wsAcc sl
            in (addOpReads c r1, wB, sl1)
          SReturn op -> (addOpReads op afterReads, wsAcc, sl)
          SPanic op  -> (addOpReads op afterReads, wsAcc, sl)
          SExit op   -> (addOpReads op afterReads, wsAcc, sl)
          _          -> (afterReads, wsAcc, sl)
      walkSeq outerReads ss wsInit sl0 =
        let go r [] ws sl = (r, ws, sl)
            go r (s : prevs) ws sl =
              let (r1, ws1, sl1) = walkStmt r s ws sl
              in go r1 prevs ws1 sl1
        in go outerReads (reverse ss) wsInit sl0
      (_, _, slotsFinal) = walkSeq smEmpty body [] slots1
      promote m (SIf _ t e) =
        case diamondResult t e of
          Just v -> case smLookup (mvName v) defCounts of
                      Just 2 -> smInsert (mvName v) () m
                      _ -> m
          Nothing -> m
      promote m _ = m
  in if elemStr "ssa" passes then
       let phis = foldl promote smEmpty body
       in case phis of
            STip -> slotsFinal
            _ -> smFromList (filter (\(name, _) -> not (smMember name phis)) (smToList slotsFinal))
     else slotsFinal

isTinyNonRecFun :: Str -> [MStmt] -> Bool
isTinyNonRecFun self body =
  let go cnt [] = cnt
      go cnt (s:ss) =
        if cnt < 0 then -1
        else case s of
          SSet _ (RCall fn _) -> if strEq fn self then -1 else go (cnt + 2) ss
          SSet _ _            -> go (cnt + 1) ss
          SIf _ t e           -> go (go (go (cnt + 1) t) e) ss
          SSwitch _ as d      -> go (foldl (\c (_, bs) -> go c bs) (go (cnt + 1) d) as) ss
          SLoop _             -> -1
          SRegion _ _ _       -> -1
          _                   -> go (cnt + 1) ss
      n = go 0 body
  in n >= 0 && n <= 8

-- Entries from outside a component retain the original ABI, including
-- out pointers and zero-argument functions that use the default CC.
emitRecursionWrapper :: Int -> Str -> Str -> Str -> Int -> [Str] -> [Str] -> IO ()
emitRecursionWrapper fd name cc ret depth params args = do
  let byVal = not (strEq ret "void")
      lhs = if byVal then "%rec.result = " else ""
      actual = if byVal then args else "ptr %out" : args
      forwarded = strAppend "i32 " (showInt depth) : actual
  hPutStrLn fd (strConcat ["define internal ",cc,ret," @",name,"(",strJoin ", " params,") noinline nounwind {"])
  hPutStrLn fd "entry:"
  emitLn fd (strConcat [lhs,"tail call ",cc,ret," @",name,".recur(",strJoin ", " forwarded,")"])
  emitLn fd (if byVal then strConcat ["ret ",ret," %rec.result"] else "ret void")
  hPutStrLn fd "}"
  hPutStrLn fd ""

-- Keep static allocations in entry and guard all observable work.
emitRecursionGuard :: Int -> EmitState -> IO EmitState
emitRecursionGuard fd st = do
  emitLn fd "%rec.empty = icmp eq i32 %rec.left, 0"
  emitLn fd "br i1 %rec.empty, label %rec.stop, label %rec.body"
  hPutStrLn fd "rec.stop:"
  emitLn fd "call void @fast_rt_panic(ptr @.rec.limit)"
  emitLn fd "unreachable"
  body <- emitLbl fd "rec.body" st
  emitLn fd "%rec.next = sub i32 %rec.left, 1"
  return body

emitFun :: [Str] -> Int -> MFun -> EmitState -> IO EmitState
emitFun passes fd f@(MFun name params ret _ body) st0 = do
  let ls = esLayouts st0
      slots = computeSlotSet passes params body
      initSsa = foldl (\m p ->
                         if isScalarMTy (mvTy p) && not (smMember (mvName p) slots)
                         then smInsert (mvName p) (strAppend "%p_" (sanitizeId (mvName p))) m
                         else m) smEmpty params
      st1 = setCurFun f ret slots initSsa st0
      isValRet = returnByVal ls ret
      retStr = if isValRet then llTy ret else "void"
      args   = map (paramArg ls) params
      normal = if isValRet then args else "ptr noalias %out":args
      pStrs = case resultBuffer of { Writer _ _ _ _ _ -> "ptr %list.dst":normal; _ -> normal }
      ccStr  = callCcStr (esFastCc st0) name
      CallPlan _ depth _ caller _ _ resultBuffer items = esCalls st1
      guarded = caller >= 0
      inlStr = if guarded then "noinline " else if isTinyNonRecFun name body then "inlinehint " else ""
      target = if guarded then strAppend name ".recur" else name
      inputs = if guarded then "i32 %rec.left":pStrs else pStrs
      maxCat = maxConcatArity body
  when guarded $ emitRecursionWrapper fd name ccStr retStr depth pStrs args
  hPutStrLn fd (strConcat ["define internal ", ccStr, retStr, " @", target, "(", strJoin ", " inputs, ") ", inlStr, "nounwind {"])
  stEntry <- emitLbl fd "entry" st1
  let Memory _ _ _ plans = esMemory stEntry
      storage (Placement name n _ _) = when (n > 0) $
        emitLn fd (strConcat ["%box_",sanitizeId name," = alloca [",showInt n," x i8], align 8"])
      storage (RecordPlacement _ _) = return ()
      storage (RefPlacement name) =
        emitLn fd (strConcat ["%ref_",sanitizeId name," = alloca i64, align 8"])
      storage (PackedPlacement name n) = when (n > 0) $
        emitLn fd (strConcat ["%packed_",sanitizeId name," = alloca [",showInt (quot n 8)," x i64], align 8"])
  case resultBuffer of
    Owner n _ -> do
      emitLn fd (strConcat ["%list.dst = alloca [",showInt n," x i8], align 8 ; caller list buffer"])
      emitLn fd "store i64 0, ptr %list.dst, align 8"
      emitLn fd "%list.limit = getelementptr inbounds i8, ptr %list.dst, i64 8"
      emitLn fd (strConcat ["store i64 ",showInt n,", ptr %list.limit, align 8"])
    _ -> return ()
  mapM_ storage (smVals plans)
  mapM_ (\p -> if passByVal ls (mvTy p) && (not (isScalarMTy (mvTy p)) || smMember (mvName p) slots) then
                 emitLn fd (strConcat ["%slot_", sanitizeId (mvName p), " = alloca ", llTy (mvTy p)])
               else return ()) params
  let locals = collectLocals body
  let allocate v = case smLookup (mvName v) plans of
        _ | smMember (mvName v) items -> return ()
        Just (RecordPlacement _ _) -> return ()
        _ -> when (not (isScalarMTy (mvTy v)) || smMember (mvName v) slots) $
               emitLn fd (strConcat ["%slot_",sanitizeId (mvName v), " = alloca ", llTy (mvTy v)])
      alias v = case smLookup (mvName v) plans of
        Just (RecordPlacement old _) ->
          emitLn fd (strConcat [varPtr v," = getelementptr i8, ptr ",varPtr old,", i64 0 ; last use"])
        _ -> return ()
  mapM_ allocate locals
  when (elemStr "demand" passes) $ mapM_ alias locals
  if maxCat > 0 then emitLn fd (strConcat ["%concat_buf = alloca [", showInt maxCat, " x %fast.list]"]) else return ()
  stBody <- if guarded then emitRecursionGuard fd stEntry else return stEntry
  mapM_ (\p -> if passByVal ls (mvTy p) && (not (isScalarMTy (mvTy p)) || smMember (mvName p) slots) then
                 emitLn fd (strConcat ["store ", llTy (mvTy p), " %p_", sanitizeId (mvName p),
                                       ", ptr %slot_", sanitizeId (mvName p)])
               else return ()) params
  st2 <- emitStmts fd body stBody
  if not (esTerminated st2) then emitLn fd "unreachable" else return ()
  hPutStrLn fd "}"
  hPutStrLn fd ""
  return st2

-- =========================================================================
-- Statement & Operand Emission
-- =========================================================================

argUsesLocalSlot :: [Layout] -> Operand -> Bool
argUsesLocalSlot ls (OVar (MVar _ ty stg)) = not (passByVal ls ty) && isLocalStorage stg
argUsesLocalSlot _  _ = False

-- Sibling calls get the same remaining depth. Only a call within the
-- current cyclic component consumes the caller's budget.
usesBuffer :: EmitState -> MVar -> Bool
usesBuffer st dst =
  let CallPlan _ _ _ _ _ _ plan _ = esCalls st
  in any (\(site,_) -> strEq site (mvName dst)) (bufferSites plan)

directCall :: EmitState -> MVar -> Str -> [Str] -> (Str,[Str])
directCall st dst callee ordinary =
  let CallPlan _ _ groups caller _ buffers _ _ = esCalls st
      args = case smLookup callee buffers of
        Just (Writer _ _ _ _ _) -> (if usesBuffer st dst then "ptr %list.dst" else "ptr null") : ordinary
        _ -> ordinary
  in if caller < 0 then (callee,args)
     else case smLookup callee groups of
       Just k | k == caller -> (strAppend callee ".recur","i32 %rec.next":args)
       _ -> (callee,args)

emitTailCall :: Int -> MVar -> Str -> [Operand] -> EmitState -> IO EmitState
emitTailCall fd dst callee ops st = do
  (argStrs, st1) <- emitCallArgs fd ops st
  let retTy = esCurRet st1
      ls    = esLayouts st1
      ccStr = callCcStr (esFastCc st1) callee
      callPfx = if usesBuffer st dst || any (argUsesLocalSlot ls) ops then strAppend "call " ccStr else strAppend "tail call " ccStr
      byVal = returnByVal ls retTy
      (target,actual) = directCall st1 dst callee (if byVal then argStrs else "ptr %out" : argStrs)
  if byVal then do
    let (t, st2) = freshTmp st1
    emitLn fd (strConcat [t, " = ", callPfx, llTy retTy, " @", target, "(", strJoin ", " actual, ")"])
    emitLn fd (strConcat ["ret ", llTy retTy, " ", t])
    return (setTerminated True st2)
  else do
    emitLn fd (strConcat [callPfx, "void @", target, "(", strJoin ", " actual, ")"])
    emitLn fd "ret void"
    return (setTerminated True st1)

-- The enclosing result is noalias. Write a unique large sub-result
-- directly into its final field, preserving the call's recursion guard.
nestedDestination :: EmitState -> MVar -> Int -> [Operand] -> Maybe Int
nestedDestination st part layout fields =
  let Memory passes _ _ _ = esMemory st
      ls = esLayouts st
  in if not (elemStr "demand" passes) || layoutHasTag (nth ls layout) ||
        returnByVal ls (mvTy part) || returnByVal ls (esCurRet st)
     then Nothing else case [k | (k,OVar v) <- zipIdx fields, mvarEq part v] of
       -- Passing a subobject address can force an otherwise dead large
       -- sibling to memory. Avoid exposing the destination in that case.
       [k] | all (\(j,x) -> j == k || returnByVal ls (operandMTy x)) (zipIdx fields) -> Just k
       _ -> Nothing

directElement :: EmitState -> MVar -> Bool
directElement st v =
  let CallPlan _ _ _ _ _ _ _ items = esCalls st
  in smMember (mvName v) items

emitStmts :: Int -> [MStmt] -> EmitState -> IO EmitState
emitStmts _  []     st = return st
emitStmts fd (SSet v (RCon i tag fields):SSet dst (RPrim "fast.listSnoc" [OInt 0,OVar xs,_]):ss) st
  | not (esTerminated st) && directElement st v = do
      (slot,st1) <- appendSlot fd dst xs (mvTy v) "0" st
      emitLn fd "; direct list element"
      st2 <- emitStoreFields fd slot i tag fields st1
      emitStmts fd ss st2
emitStmts fd (SSet v (RCon i tag fields):SSet dst (RAlloc j _ [_,xs]):ss) st
  | not (esTerminated st) && directElement st v = do
      emitLn fd "; direct list element"
      st1 <- emitCons fd dst j (\ptr -> emitStoreFields fd ptr i tag fields) xs st
      emitStmts fd ss st1
emitStmts fd (s@(SSet child (RCall callee args)):rest@[SSet dst (RCon layout 0 fields),SReturn (OVar rv)]) st
  | not (esTerminated st) && mvarEq dst rv =
    case nestedDestination st child layout fields of
      Just k -> do
        (ops, st1) <- emitCallArgs fd args st
        let sty = conStructTy (esLayouts st) layout 0
            (slot,st2) = freshTmp st1
            (fn,actual) = directCall st child callee (strAppend "ptr " slot : ops)
            cc = callCcStr (esFastCc st) callee
            other = filter (\(index,_) -> index /= k) (zipIdx fields)
        emitLn fd (strConcat [slot," = getelementptr inbounds ",sty,", ptr %out, i32 0, i32 ",showInt k," ; direct result"])
        emitLn fd (strConcat ["call ",cc,"void @",fn,"(",strJoin ", " actual,")"])
        emitLn fd "; fhs.materialize"
        st3 <- emitStoreFieldList fd "%out" layout 0 sty other st2
        emitLn fd "ret void"
        return (setTerminated True st3)
      Nothing -> do
        st1 <- emitStmt fd s st
        emitStmts fd rest st1
emitStmts fd (SSet dst (RCall callee ops) : SReturn (OVar rv) : _) st
  | not (esTerminated st) && strEq (mvName dst) (mvName rv) =
      emitTailCall fd dst callee ops st
emitStmts fd (SSet dst (RCon layIdx tag ops) : SReturn (OVar rv) : _) st
  | not (esTerminated st) && strEq (mvName dst) (mvName rv) && not (returnByVal (esLayouts st) (esCurRet st)) = do
      st1 <- emitStoreFields fd "%out" layIdx tag ops st
      emitLn fd "ret void"
      return (setTerminated True st1)
emitStmts fd (s:ss) st =
  if esTerminated st then return st
  else do
    st1 <- emitStmt fd s st
    emitStmts fd ss st1

loadScalar :: Int -> Operand -> EmitState -> IO (Str, EmitState)
loadScalar _  (OInt k)  st = return (showInt k, st)
loadScalar _ (OFloat w k) st =
  return (strConcat ["bitcast (i", showInt (fpBits w), " ", showInt k, " to ", llTy (MFloat w), ")"], st)
loadScalar _  (OBool b) st = return (if b then "true" else "false", st)
loadScalar _  OUnit     st = return ("0", st)
loadScalar _  (OStr s)  st =
  let ((sym, len), st1) = internStrLit s st
  in return (strConcat ["{ ptr ", sym, ", i64 ", showInt len, " }"], st1)
loadScalar _  (OStrList _ s) st =
  if strNull s then return ("zeroinitializer", st)
  else let ((sym, len), st1) = internStrList s st
       in return (strConcat ["{ ptr ", sym, ", i64 ", showInt (len * 2), " }"], st1)
loadScalar fd (OVar v)  st =
  case smLookup (mvName v) (esSsa st) of
    Just val -> return (val, st)
    Nothing  -> do
      let (t, st1) = freshTmp st
      emitLn fd (strConcat [t, " = load ", llTy (mvTy v), ", ptr ", varPtrRef (esLayouts st1) v])
      return (t, st1)

loadStrParts :: Int -> Operand -> EmitState -> IO (Str, Str, EmitState)
loadStrParts _ (OStr s) st =
  let ((sym, len), st1) = internStrLit s st
  in return (sym, showInt len, st1)
loadStrParts fd (OVar v) st = do
  (sv, st1) <- loadScalar fd (OVar v) st
  let (p, st2) = freshTmp st1
      (l, st3) = freshTmp st2
  emitLn fd (strConcat [p, " = extractvalue { ptr, i64 } ", sv, ", 0"])
  emitLn fd (strConcat [l, " = extractvalue { ptr, i64 } ", sv, ", 1"])
  return (p, l, st3)
loadStrParts _ _ _ = die "internal error: expected Str operand"

-- Recognize a complete, checked binary64 row update by data flow. The
-- seven live values may appear in any parameter order. Reject other work,
-- changed invariants, different update targets and non-unit increments.
rowMaddArgs :: [MStmt] -> Maybe [Operand]
rowMaddArgs [SSet test (RPrim eq [OVar j,OVar n]),
             SIf (OVar cond) [SReturn (OVar out)] work] =
  case take 10 work of
    [ SSet db (RPrim dm [OVar dr, OVar dn])
      , SSet di (RPrim da [OVar db1, OVar dj])
      , SSet dx (RPrim loadD [OVar dst, OVar di1])
      , SSet sb (RPrim sm [OVar sr, OVar sn])
      , SSet si (RPrim sa [OVar sb1, OVar sj])
      , SSet sx (RPrim loadS [OVar src, OVar si1])
      , SSet prod (RPrim mul [OVar scale, OVar sx1])
      , SSet val (RPrim add [OVar dx1, OVar prod1])
      , SSet inc (RPrim plus [OVar j1, OInt 1])
      , SSet written (RPrim poke [OVar dst1, OVar di2, OVar val1]) ] ->
        let roles = [dst,src,dr,sr,n,j,scale]
            temps = [test,db,di,dx,sb,si,sx,prod,val,inc,written]
            copies at = [(v,x) | SSet v (RAtom (OVar x)) <- take 7 (drop at work)]
            saves = copies 10
            restores = copies 17
            unique [] = True
            unique (v:vs) = not (any (\x -> strEq (mvName v) (mvName x)) vs) && unique vs
            next v = if mvarEq v j then inc else if mvarEq v dst then written else v
            carried v = any (\(tmp,x) -> mvarEq x (next v) &&
                         any (\(target,y) -> mvarEq target v && mvarEq y tmp) restores) saves
            ends = case drop 24 work of { [SContinue] -> True; _ -> False }
            operands = [(cond,test),(out,dst),(dn,n),(db1,db),(dj,j),(di1,di),
                        (sn,n),(sb1,sb),(sj,j),(si1,si),(sx1,sx),(dx1,dx),
                        (prod1,prod),(j1,j),(dst1,dst),(di2,di),(val1,val)]
        in if ends && strEq eq "==" && strEq dm "*" && strEq sm "*" &&
              strEq da "+" && strEq sa "+" && strEq plus "+" &&
              strEq loadD "fast.packedAt" && strEq loadS "fast.packedAt" &&
              strEq mul "fast.f64.mul" && strEq add "fast.f64.add" &&
              strEq poke "fast.listPoke" && all (\(x,y) -> mvarEq x y) operands &&
              length saves == 7 && length restores == 7 &&
              unique (roles ++ temps ++ map fst saves) && all carried roles
           then Just (map OVar roles) else Nothing
    _ -> Nothing
rowMaddArgs _ = Nothing

-- A row can be combined with its caller only when there is no prologue
-- except the initial parameter copies. A permutation covers every role.
rowOrder :: MFun -> Maybe [Int]
rowOrder = loopOrder rowMaddArgs

panelOrder :: StrMap [Int] -> MFun -> Maybe [Int]
panelOrder rows = loopOrder (\body -> case panelArgs rows body of
  Just (_,roles) -> Just roles
  _ -> Nothing)

loopOrder :: ([MStmt] -> Maybe [Operand]) -> MFun -> Maybe [Int]
loopOrder match (MFun _ ps _ _ ss) =
  case drop 7 ss of
    [SLoop body] | length ps == 7 -> case match body of
      Just roles ->
        let copies = [(i,v) | (i,SSet v (RAtom (OVar p))) <- zipIdx (take 7 ss),
                               mvarEq p (nth ps i)]
            order = [i | OVar role <- roles, (i,v) <- copies, mvarEq role v]
        in if length copies == 7 && length order == 7 &&
              all (\op -> case op of { OVar v -> any (\(_,u) -> mvarEq v u) copies; _ -> False }) roles
           then Just order else Nothing
      _ -> Nothing
    _ -> Nothing

-- Match a reduction over rows. The lifted inner function may receive its
-- seven parameters in any order. The original loop handles every suffix,
-- including the full reduction if either input overlaps the output.
panelArgs :: StrMap [Int] -> [MStmt] -> Maybe (MVar,[Operand])
panelArgs rows [SSet t (RPrim eq [OVar p,OVar k]), SIf (OVar cond) [SReturn (OVar c)] work] =
  case take 5 work of
    [ SSet inc (RPrim step [OVar q,OInt 1]), SSet base (RPrim mul [OVar r,OVar k1])
      , SSet ix (RPrim plus [OVar base1,OVar p1]), SSet x (RPrim at [OVar a,OVar ix1])
      , SSet out (RCall target args) ] | length args == 7 ->
        case smLookup target rows of
          Just order -> case map (nth args) order of
            [OVar c1,OVar b,OVar r1,OVar p2,OVar n,OInt 0,OVar x1] ->
              let roles = [c,a,b,r,k,n,p]
                  vs = [v | SSet v (RAtom _) <- take 7 (drop 12 work)]
                  next v = OVar (if mvarEq v p then inc else if mvarEq v c then out else v)
                  same = [(cond,t),(q,p),(k1,k),(base1,base),(p1,p),(ix1,ix),(c1,c),(r1,r),(p2,p),(x1,x)]
                  unique [] = True
                  unique (v:rest) = all (\u -> not (strEq (mvName v) (mvName u))) rest && unique rest
              in if strEq eq "==" && strEq step "+" && strEq mul "*" && strEq plus "+" &&
                    strEq at "fast.packedAt" && all (\(u,v) -> mvarEq u v) same &&
                    unique (t:inc:base:ix:x:out:roles) && all (\v -> any (mvarEq v) vs) roles &&
                    equivalent (drop 5 work) (fst (emitTailContinue vs (map next vs) 0))
                 then Just (p,map OVar roles) else Nothing
            _ -> Nothing
          _ -> Nothing
    _ -> Nothing
panelArgs _ _ = Nothing

-- Move a reduction strip across output rows only for a perfect nest.
-- The inner reduction starts at zero and no other work intervenes.
matrixArgs :: StrMap [Int] -> [MStmt] -> Maybe (MVar,[Operand])
matrixArgs panels [SSet t (RPrim "==" [OVar i,OVar m]),SIf (OVar cond) [SReturn (OVar c)]
    (SSet inc (RPrim "+" [OVar j,OInt 1]):SSet out (RCall target args):rest)]
  | length args == 7 && mvarEq cond t && mvarEq i j =
    case smLookup target panels of
      Just order -> case map (nth args) order of
        [OVar dst,OVar a,OVar b,OVar r,OVar k,OVar n,OInt 0] ->
          let roles = [c,a,b,i,m,k,n]
              names = map mvName (t:inc:out:roles)
              vs = [v | SSet v (RAtom _) <- take 7 (drop 7 rest)]
              next v = OVar (if mvarEq v i then inc else if mvarEq v c then out else v)
          in if mvarEq dst c && mvarEq r i && length names == length (nubStr names) &&
                all (\v -> any (mvarEq v) vs) roles &&
                equivalent rest (fst (emitTailContinue vs (map next vs) 0))
             then Just (i,map OVar roles) else Nothing
        _ -> Nothing
      _ -> Nothing
matrixArgs _ _ = Nothing

-- Recognize both integer partition points by data flow, including both
-- complete simultaneous assignments. No ordering assumption on the input:
-- a fast probe must inspect exactly the same midpoint as a checked probe.
partitionArgs :: [MStmt] -> Maybe [Operand]
partitionArgs
  [SSet test (RPrim "==" [OVar lo,OVar hi]),SIf (OVar cond) [SReturn (OVar result)]
    [SSet diff (RPrim "-" [OVar h,OVar l]),SSet half (RPrim "quot" [OVar d,OInt 2]),
     SSet mid (RPrim "+" [OVar base,OVar offset]),
     SSet value (RPrim "fast.packedAt" [OVar xs,OVar index]),
     SSet cmp (RPrim op [OVar item,OVar key]),
     SIf (OVar branch) (SSet next (RPrim "+" [OVar m,OInt 1]):right) left]] =
  let roles = [xs,key,lo,hi]
      vars = [v | SSet v (RAtom _) <- take 4 (drop 4 right)]
      args x y = map (\v -> OVar (if mvarEq v lo then x else if mvarEq v hi then y else v)) vars
      (yes,n) = emitTailContinue vars (args next hi) 0
      (no,_) = emitTailContinue vars (args lo mid) n
      same = [(cond,test),(result,lo),(h,hi),(l,lo),(d,diff),(base,lo),(offset,half),
              (index,mid),(item,value),(branch,cmp),(m,mid)]
      names = map mvName (roles ++ [test,diff,half,mid,value,cmp,next] ++
                [v | SSet v _ <- take 4 right ++ take 4 left])
  in if elemStr op ["<","<="] && mtyEq (mvTy value) MInt && mtyEq (mvTy key) MInt &&
        all (\(x,y) -> mvarEq x y) same && length (nubStr names) == length names &&
        all (\v -> any (mvarEq v) vars) roles && equivalent right yes && equivalent left no
     then Just (map OVar roles ++ [OBool (strEq op "<=")]) else Nothing
partitionArgs _ = Nothing

emitPartitionGuard :: Int -> [MStmt] -> EmitState -> IO EmitState
emitPartitionGuard fd body st =
  case partitionArgs body of
    Nothing -> return st
    Just args -> do
      (actual, st1) <- emitCallArgs fd args st
      let (result, st2) = freshTmp st1
          (ok, st3) = freshTmp st2
          (done, st4) = freshLabel "partition_done" st3
          (slow, st5) = freshLabel "partition_checked" st4
      emitLn fd (strConcat [result," = call i64 @fh_try_partition(",strJoin ", " actual,")"])
      emitLn fd (strConcat [ok," = icmp sge i64 ",result,", 0"])
      emitLn fd (strConcat ["br i1 ",ok,", label %",done,", label %",slow])
      hPutStrLn fd (strAppend done ":")
      emitLn fd (strAppend "ret i64 " result)
      emitLbl fd slow st5

-- A failed guard performs no writes and resumes the original loop. This
-- retains the order of any updates before the first out-of-bounds access.
emitRowGuard :: Int -> [MStmt] -> EmitState -> IO EmitState
emitRowGuard fd body st =
  let Memory passes _ _ _ = esMemory st
      CallPlan _ _ _ _ (rows,panels) _ _ _ = esCalls st
  in case (if elemStr "bounds" passes then rowMaddArgs body else Nothing) of
       Nothing -> case panelArgs rows body of
         Just (p,args) | isSlotVar st p -> do
           (actual, st1) <- emitCallArgs fd args st
           storeInstr fd p (strConcat ["call i64 @fh_try_panel_madd(",strJoin ", " actual,")"]) st1
         _ -> case matrixArgs panels body of
           Just (i,args) | isSlotVar st i -> do
             (actual, st1) <- emitCallArgs fd args st
             storeInstr fd i (strConcat ["call i64 @fh_try_matrix_madd(",strJoin ", " actual,")"]) st1
           _ -> if elemStr "bounds" passes then emitPartitionGuard fd body st else return st
       Just args -> do
         (actual, st1) <- emitCallArgs fd args st
         let (ok, st2) = freshTmp st1
             (done, st3) = freshLabel "row_done" st2
             (slow, st4) = freshLabel "row_checked" st3
         emitLn fd (strConcat [ok," = call i1 @fh_try_row_madd(",strJoin ", " actual,")"])
         emitLn fd (strConcat ["br i1 ",ok,", label %",done,", label %",slow])
         hPutStrLn fd (strAppend done ":")
         emitLn fd (strAppend "ret " (head actual))
         emitLbl fd slow st4

emitStmt :: Int -> MStmt -> EmitState -> IO EmitState
emitStmt fd stmt st =
  case stmt of
    SSet dst rhs -> emitSet fd dst rhs st

    SIf cond tStmts eStmts -> do
      (cv, st1) <- loadScalar fd cond st
      let (lThen, st2) = freshLabel "then" st1
          (lElse, st3) = freshLabel "else" st2
          (lJoin, st4) = freshLabel "endif" st3
          ssa0 = esSsa st4
      emitLn fd (strConcat ["br i1 ", cv, ", label %", lThen, ", label %", lElse])
      stT0 <- emitLbl fd lThen (setTerminated False st4)
      stT <- emitStmts fd tStmts stT0
      let tTerm = esTerminated stT
      when (not tTerm) $ emitLn fd (strAppend "br label %" lJoin)
      stE0 <- emitLbl fd lElse (setSsa ssa0 (setTerminated False stT))
      stE <- emitStmts fd eStmts stE0
      let eTerm = esTerminated stE
      when (not eTerm) $ emitLn fd (strAppend "br label %" lJoin)
      let stBase = setSsa ssa0 stE
      if tTerm && eTerm
        then return (setTerminated True stBase)
        else do
          stJ <- emitLbl fd lJoin (setTerminated False stBase)
          case diamondResult tStmts eStmts of
            Just dst | not (isSlotVar stJ dst) && not (tTerm || eTerm) ->
              case (smLookup (mvName dst) (esSsa stT), smLookup (mvName dst) (esSsa stE)) of
                (Just tv, Just ev) ->
                  storeInstr fd dst (strConcat ["phi ", llTy (mvTy dst), " [ ", tv, ", %", esCurLbl stT,
                                               " ], [ ", ev, ", %", esCurLbl stE, " ]"]) stJ
                _ -> die "internal error: missing SSA diamond input"
            _ -> return stJ

    SSwitch scr alts defStmts -> do
      (sv, st1) <- loadScalar fd scr st
      let (lDef,  st2) = freshLabel "sw_def" st1
          (lJoin, st3) = freshLabel "sw_end" st2
          mkLbls []             s acc = (reverse acc, s)
          mkLbls ((tag, ss):rs) s acc =
            let (l, s1) = freshLabel (strAppend "sw_c" (showInt tag)) s
            in mkLbls rs s1 ((tag, l, ss) : acc)
          (altLbls, st4) = mkLbls alts st3 []
          ssa0 = esSsa st4
          tableEntries = strConcat (map (\(tag, l, _) -> strConcat ["\n    i64 ", showInt tag, ", label %", l]) altLbls)
      emitLn fd (strConcat ["switch i64 ", sv, ", label %", lDef, " [", tableEntries, "\n  ]"])
      (allAltTerm, st5) <- emitSwitchAlts fd lJoin ssa0 altLbls True st4
      stD0 <- emitLbl fd lDef (setSsa ssa0 (setTerminated False st5))
      stD <- emitStmts fd defStmts stD0
      let dTerm = esTerminated stD
      when (not dTerm) $ emitLn fd (strAppend "br label %" lJoin)
      let stBase = setSsa ssa0 stD
      if dTerm && allAltTerm
        then return (setTerminated True stBase)
        else do
          stJ <- emitLbl fd lJoin (setTerminated False stBase)
          return stJ

    SLoop body -> do
      checked <- emitRowGuard fd body st
      let (lHead, st1) = freshLabel "loop_head" checked
          oldHead = esLoopHead st1
          ssa0 = esSsa st1
      emitLn fd (strAppend "br label %" lHead)
      stH <- emitLbl fd lHead (beginLoop lHead body st1)
      st2 <- emitStmts fd body stH
      return (setSsa ssa0 (setLoopHead oldHead True st2))

    SContinue ->
      case esLoopHead st of
        Just (lHead,suffix) -> do
          emitLn fd (strConcat ["br label %",lHead,suffix])
          return (setTerminated True st)
        Nothing -> die "internal error: SContinue outside SLoop in LLVM emitter"

    SRegion cap _dst body -> do
      (cv, st1) <- loadScalar fd cap st
      let Memory passes _ facts plans = esMemory st1
          cost = if elemStr "regions" passes then usageWithPlans (esLayouts st1) facts plans body else Nothing
          empty = case cost of { Just (Usage 0 0 0) -> True; _ -> False }
          enter = if empty then "check" else "enter"
      case cost of
        Just (Usage _ peak depth) ->
          emitLn fd (strConcat ["; region peak <= ",showInt peak,", extra depth <= ",showInt depth])
        _ -> return ()
      emitLn fd (strConcat ["call void @fast_rt_region_",enter,"(i64 ", cv, ")"])
      let oldHead = esLoopHead st1
      st2 <- emitStmts fd body (setLoopHead Nothing False st1)
      let term = esTerminated st2
      when (not empty && not term) $ emitLn fd "call void @fast_rt_region_exit()"
      return (setLoopHead oldHead term st2)

    SReturn op -> do
      let retTy = esCurRet st
          ls    = esLayouts st
      if isScalarMTy retTy then do
        (val, st1) <- loadScalar fd op st
        emitLn fd (strConcat ["ret ", llTy retTy, " ", val])
        return (setTerminated True st1)
      else case op of
             OVar v -> do
               let (val, st1) = freshTmp st
               emitLn fd (strConcat [val, " = load ", llTy retTy, ", ptr ", varPtrRef ls v])
               if returnByVal ls retTy then
                 emitLn fd (strConcat ["ret ", llTy retTy, " ", val])
               else do
                 emitLn fd (strConcat ["store ", llTy retTy, " ", val, ", ptr %out"])
                 emitLn fd "ret void"
               return (setTerminated True st1)
             _ -> die "internal error: non-variable aggregate return"

    STrap msg -> do
      let (sym, st1) = internMsg msg st
      emitLn fd (strConcat ["call void @fast_rt_panic(ptr ", sym, ")"])
      emitLn fd "unreachable"
      return (setTerminated True st1)

    SPanic op -> do
      (p, l, st1) <- loadStrParts fd op st
      emitLn fd (strConcat ["call void @fast_rt_panic_str(ptr ", p, ", i64 ", l, ")"])
      emitLn fd "unreachable"
      return (setTerminated True st1)

    SExit op -> do
      (c, st1) <- loadScalar fd op st
      emitLn fd (strConcat ["call void @fast_rt_exit(i64 ", c, ")"])
      emitLn fd "unreachable"
      return (setTerminated True st1)

emitSwitchAlts :: Int -> Str -> StrMap Str -> [(Int, Str, [MStmt])] -> Bool -> EmitState -> IO (Bool, EmitState)
emitSwitchAlts _  _     _    []               allT st = return (allT, st)
emitSwitchAlts fd lJoin ssa0 ((_, l, ss):rs)  allT st = do
  st0 <- emitLbl fd l (setSsa ssa0 (setTerminated False st))
  st1 <- emitStmts fd ss st0
  let t = esTerminated st1
  when (not t) $ emitLn fd (strAppend "br label %" lJoin)
  emitSwitchAlts fd lJoin ssa0 rs (allT && t) st1

-- =========================================================================
-- RHS, Aggregate Fields, Calls, and Primitives Emission
-- =========================================================================

emitStoreFields :: Int -> Str -> Int -> Int -> [Operand] -> EmitState -> IO EmitState
emitStoreFields fd basePtr layIdx tag ops st0 = do
  emitLn fd "; fhs.materialize"
  let ls  = esLayouts st0
      ly  = nth ls layIdx
      sty = conStructTy ls layIdx tag
  if layoutHasTag ly then emitLn fd (strConcat ["store ", emitTagType st0 ly, " ", showInt tag, ", ptr ", basePtr]) else return ()
  emitStoreFieldList fd basePtr layIdx tag sty (zipIdx ops) st0

emitStoreFieldList :: Int -> Str -> Int -> Int -> Str -> [(Int, Operand)] -> EmitState -> IO EmitState
emitStoreFieldList _  _       _      _   _   []              st = return st
emitStoreFieldList fd basePtr layIdx tag sty ((fIdx, op):rs) st = do
  let ft   = operandMTy op
      gIdx = fieldGepIdx (esLayouts st) layIdx tag fIdx
      (fp, st1) = freshTmp st
  emitLn fd (strConcat [fp, " = getelementptr inbounds ", sty, ", ptr ", basePtr, ", i32 0, i32 ", showInt gIdx])
  st2 <- emitStoreAnyOp fd ft op fp st1
  emitStoreFieldList fd basePtr layIdx tag sty rs st2

emitStoreAnyOp :: Int -> MTy -> Operand -> Str -> EmitState -> IO EmitState
emitStoreAnyOp fd ty op targetPtr st =
  if isScalarMTy ty then do
    (val, st1) <- loadScalar fd op st
    emitLn fd (strConcat ["store ", llTy ty, " ", val, ", ptr ", targetPtr, wideAlign ty])
    return st1
  else case op of
         OVar v -> do
           let (val, st1) = freshTmp st
           emitLn fd (strConcat [val, " = load ", llTy ty, ", ptr ", varPtrRef (esLayouts st1) v])
           emitLn fd (strConcat ["store ", llTy ty, " ", val, ", ptr ", targetPtr, wideAlign ty])
           return st1
         _ -> die "internal error: aggregate operand must be variable"

loadAdtPtr :: Int -> MVar -> EmitState -> IO (Int, Str, EmitState)
loadAdtPtr fd v st =
  case mvTy v of
    MData layIdx -> return (layIdx, varPtrRef (esLayouts st) v, st)
    MBox  layIdx -> do
      (p, st1) <- loadScalar fd (OVar v) st
      return (layIdx, p, st1)
    _ -> die "internal error: loadAdtPtr on non-ADT"

emitCallArgs :: Int -> [Operand] -> EmitState -> IO ([Str], EmitState)
emitCallArgs fd ops0 st0 =
  let ls = esLayouts st0
      go []       st acc = return (reverse acc, st)
      go (op:ops) st acc =
        let ty = operandMTy op
        in if isScalarMTy ty then do
             (val, st1) <- loadScalar fd op st
             go ops st1 (strConcat [llTy ty, " ", val] : acc)
           else case op of
                  OVar v ->
                    if passByVal ls ty then do
                      let (val, st1) = freshTmp st
                      emitLn fd (strConcat [val, " = load ", llTy ty, ", ptr ", varPtrRef ls v])
                      go ops st1 (strConcat [llTy ty, " ", val] : acc)
                    else go ops st (strAppend "ptr " (varPtrRef ls v) : acc)
                  _ -> die "internal error: non-variable aggregate call argument"
  in go ops0 st0 []

-- Let LLVM compute the actual ABI stride, including padding in aggregate elements.
llvmStride :: Str -> Str
llvmStride ty = strConcat ["ptrtoint (ptr getelementptr (", ty, ", ptr null, i64 1) to i64)"]

listElemTy :: EmitState -> Int -> MTy
listElemTy st i =
  case listElement (nth (esLayouts st) i) of
    Just et -> et
    Nothing -> die "internal error: invalid list layout"

emitCons :: Int -> MVar -> Int -> (Str -> EmitState -> IO EmitState) -> Operand -> EmitState -> IO EmitState
emitCons fd dst i writeHead xs st = do
  let ty = strAppend "%L" (showInt i)
      (cell, st1) = freshTmp st
      (tailPtr, st2) = freshTmp st1
      build = if usesBuffer st dst then "@fh_cons_into(ptr %list.dst, i64 " else "@fh_alloc(i64 "
  emitLn fd (strConcat [cell, " = call ptr ",build, llvmStride ty, ")"])
  st3 <- writeHead cell st2
  emitLn fd (strConcat [tailPtr, " = getelementptr inbounds ", ty, ", ptr ", cell, ", i32 0, i32 1"])
  st4 <- emitStoreAnyOp fd (operandMTy xs) xs tailPtr st3
  storeInstr fd dst (strConcat ["insertvalue %fast.list zeroinitializer, ptr ", cell, ", 0"]) st4

emitSet :: Int -> MVar -> MRhs -> EmitState -> IO EmitState
emitSet fd dst@(MVar _ (MList _) _) (RConstCell _ _) st =
  bindVal fd dst "zeroinitializer" st
emitSet fd dst@(MVar _ (MList i) _) (RAlloc _ _ [x, xs]) st = do
  emitCons fd dst i (emitStoreAnyOp fd (operandMTy x) x) xs st
emitSet fd dst (RTag op) st | (case operandMTy op of { MList _ -> True; _ -> False }) = do
  (xs, st1) <- loadScalar fd op st
  let (base, st2) = freshTmp st1
      (nonempty, st3) = freshTmp st2
  emitLn fd (strConcat [base, " = extractvalue %fast.list ", xs, ", 0"])
  emitLn fd (strConcat [nonempty, " = icmp ne ptr ", base, ", null"])
  storeInstr fd dst (strConcat ["zext i1 ", nonempty, " to i64"]) st3
emitSet fd dst (RField op _ field) st | (case operandMTy op of { MList _ -> True; _ -> False }) =
  let i = case operandMTy op of { MList k -> k; _ -> 0 }
  in do
    (xs, st1) <- loadScalar fd op st
    if field == 0 then do
      let et = llTy (mvTy dst)
          (slot, st2) = freshTmp st1
      emitLn fd (strConcat [slot, " = extractvalue %fast.list ", xs, ", 0"])
      if isScalarMTy (mvTy dst) then storeInstr fd dst (strConcat ["load ", et, ", ptr ", slot, wideAlign (mvTy dst)]) st2
      else do
        let (fv, st3) = freshTmp st2
        emitLn fd (strConcat [fv, " = load ", et, ", ptr ", slot])
        emitLn fd (strConcat ["store ", et, " ", fv, ", ptr ", varPtr dst])
        return st3
    else
      let offset = strConcat ["ptrtoint (ptr getelementptr (%L", showInt i, ", ptr null, i32 0, i32 1) to i64)"]
          stride = llvmStride (llTy (listElemTy st i))
      in storeInstr fd dst (strConcat ["call %fast.list @fh_list_tail(%fast.list ", xs, ", i64 ", stride, ", i64 ", offset, ")"]) st1
emitSet fd dst rhs st =
  case rhs of
    RAtom op ->
      if isScalarMTy (mvTy dst) then do
        (val, st1) <- loadScalar fd op st
        bindVal fd dst val st1
      else emitStoreAnyOp fd (mvTy dst) op (varPtr dst) st

    RPrim p ops -> emitPrim fd dst p ops st

    RParallel mode name w n captures -> do
      (args, st1) <- emitCallArgs fd (w : n : captures) st
      let ty = if parReduces mode then "i64" else "%fast.list"
      storeInstr fd dst (strConcat ["call fastcc ", ty, " @launch.", name, "(", strJoin ", " args, ")"]) st1

    RCall callee ops -> do
      (argStrs, st1) <- emitCallArgs fd ops st
      let ls = esLayouts st1
          ccStr = callCcStr (esFastCc st1) callee
          byVal = returnByVal ls (mvTy dst)
          (target,actual) = directCall st1 dst callee (if byVal then argStrs else strAppend "ptr " (varPtr dst):argStrs)
      if isScalarMTy (mvTy dst) then
        storeInstr fd dst (strConcat ["call ", ccStr, llTy (mvTy dst), " @", target, "(", strJoin ", " actual, ")"]) st1
      else if byVal then do
        let (rv, st2) = freshTmp st1
        emitLn fd (strConcat [rv, " = call ", ccStr, llTy (mvTy dst), " @", target, "(", strJoin ", " actual, ")"])
        emitLn fd (strConcat ["store ", llTy (mvTy dst), " ", rv, ", ptr ", varPtr dst])
        return st2
      else do
        emitLn fd (strConcat ["call ", ccStr, "void @", target, "(", strJoin ", " actual, ")"])
        return st1

    RCon layIdx tag ops ->
      let Memory _ _ _ plans = esMemory st
      in case smLookup (mvName dst) plans of
        Just (RecordPlacement _ skip) ->
          let changed = filter (\(k,_) -> not (elem k skip)) (zipIdx ops)
          in emitStoreFieldList fd (varPtr dst) layIdx tag (conStructTy (esLayouts st) layIdx tag) changed st
        _ -> emitStoreFields fd (varPtr dst) layIdx tag ops st

    RAlloc layIdx tag ops -> do
      let ls = esLayouts st
          allocTy = if null ops then "i64" else conStructTy ls layIdx tag
          Memory _ _ _ plans = esMemory st
      case smLookup (mvName dst) plans of
        Nothing -> do
          let (cell, st1) = freshTmp st
          emitLn fd (strConcat [cell, " = call ptr @fh_alloc(i64 ", llvmStride allocTy, ")"])
          st2 <- emitStoreFields fd cell layIdx tag ops st1
          bindVal fd dst cell st2
        Just (RecordPlacement _ _) -> die "internal error: box has record storage"
        Just (RefPlacement _) -> die "internal error: box has ref storage"
        Just (PackedPlacement _ _) -> die "internal error: box has packed storage"
        Just (Placement name _ patch skip) -> do
          let cell = strAppend "%box_" (sanitizeId name)
              fields = filter (\(k,_) -> not (elem k skip)) (zipIdx ops)
          st1 <- if patch then emitStoreFieldList fd cell layIdx tag allocTy fields st
                 else emitStoreFields fd cell layIdx tag ops st
          bindVal fd dst cell st1

    RConstCell layIdx tag -> do
      let (sym, st1) = internConstCell layIdx tag st
      bindVal fd dst sym st1

    RTag op ->
      case op of
        OVar v -> do
          (layIdx, basePtr, st1) <- loadAdtPtr fd v st
          let ly = nth (esLayouts st1) layIdx
          if not (layoutHasTag ly) then bindVal fd dst "0" st1
          else if strEq (emitTagType st1 ly) "i8" then do
            let (tag, st2) = freshTmp st1
            emitLn fd (strConcat [tag, " = load i8, ptr ", basePtr])
            storeInstr fd dst (strConcat ["zext i8 ", tag, " to i64"]) st2
          else storeInstr fd dst (strConcat ["load i64, ptr ", basePtr]) st1
        _ -> die "internal error: RTag on non-variable"

    RField op tag fIdx ->
      case op of
        OVar v -> do
          (layIdx, basePtr, st1) <- loadAdtPtr fd v st
          let ls   = esLayouts st1
              sty  = conStructTy ls layIdx tag
              gIdx = fieldGepIdx ls layIdx tag fIdx
              (fp, st2) = freshTmp st1
          emitLn fd (strConcat [fp, " = getelementptr inbounds ", sty, ", ptr ", basePtr, ", i32 0, i32 ", showInt gIdx])
          if isScalarMTy (mvTy dst) then
            storeInstr fd dst (strConcat ["load ", llTy (mvTy dst), ", ptr ", fp, wideAlign (mvTy dst)]) st2
          else do
            let (fv, st3) = freshTmp st2
            emitLn fd (strConcat [fv, " = load ", llTy (mvTy dst), ", ptr ", fp])
            emitLn fd (strConcat ["store ", llTy (mvTy dst), " ", fv, ", ptr ", varPtr dst])
            return st3
        _ -> die "internal error: RField on non-variable"

emitFfiCall :: Int -> MVar -> Str -> Bool -> Str -> [Str] -> [Operand] -> EmitState -> IO EmitState
emitFfiCall fd dst callee isDyn retD argDs ops st0 = do
  extend <- ffiExtendsNarrow
  (fpVal, realOps, stA) <-
    if isDyn then
      case ops of
        (fpOp : rs) -> do
          (vfp, s1) <- loadScalar fd fpOp st0
          let (p, s2) = freshTmp s1
          emitLn fd (strConcat [p, " = inttoptr i64 ", vfp, " to ptr"])
          return (p, rs, s2)
        [] -> die "internal error: ffi.dyn missing FunPtr"
    else return (strAppend "@" callee, ops, st0)
  let marshalArg (d, op) s = do
        (v, s1) <- loadScalar fd op s
        if strEq d "i8s" || strEq d "i8u" || strEq d "i16s" || strEq d "i16u" || strEq d "i32s" || strEq d "i32u" then do
          let lt = ffiLlTy d
              (tv, s2) = freshTmp s1
          emitLn fd (strConcat [tv, " = trunc i64 ", v, " to ", lt])
          return (strConcat [ffiParam extend d, " ", tv], s2)
        else if strEq d "bool" then do
          let (tv, s2) = freshTmp s1
          emitLn fd (strConcat [tv, " = zext i1 ", v, " to i8"])
          return (strConcat [ffiParam extend d, " ", tv], s2)
        else if strEq d "ptr" then do
          let (tv, s2) = freshTmp s1
          emitLn fd (strConcat [tv, " = inttoptr i64 ", v, " to ptr"])
          return (strAppend "ptr " tv, s2)
        else if strEq d "f32" then return (strAppend "float " v, s1)
        else if strEq d "f64" then return (strAppend "double " v, s1)
        else return (strAppend "i64 " v, s1)
      marshalAll [] s acc = return (reverse acc, s)
      marshalAll (x:xs) s acc = do
        (a, s1) <- marshalArg x s
        marshalAll xs s1 (a : acc)
  (cArgs, stB) <- marshalAll (zip argDs realOps) stA []
  let llRet = ffiLlTy retD
      callTail = strConcat [fpVal, "(", strJoin ", " cArgs, ")"]
  if strEq retD "void" then do
    emitLn fd (strAppend "call void " callTail)
    bindUnit fd dst stB
  else do
    let (rv, stC) = freshTmp stB
    emitLn fd (strConcat [rv, " = call ", ffiReturn extend retD, " ", callTail])
    if strEq retD "i8s" || strEq retD "i16s" || strEq retD "i32s" then
      storeInstr fd dst (strConcat ["sext ", llRet, " ", rv, " to i64"]) stC
    else if strEq retD "i8u" || strEq retD "i16u" || strEq retD "i32u" then
      storeInstr fd dst (strConcat ["zext ", llRet, " ", rv, " to i64"]) stC
    else if strEq retD "bool" then
      storeInstr fd dst (strConcat ["icmp ne i8 ", rv, ", 0"]) stC
    else if strEq retD "ptr" then
      storeInstr fd dst (strConcat ["ptrtoint ptr ", rv, " to i64"]) stC
    else bindVal fd dst rv stC

emitPrim :: Int -> MVar -> Str -> [Operand] -> EmitState -> IO EmitState
emitPrim fd dst p ops st =
  if strStartsWith "ffi.addr:" p then do
    let sym = strDrop 9 p
    storeInstr fd dst (strConcat ["ptrtoint ptr @", sym, " to i64"]) st
  else if strStartsWith "ffi.call:" p then
    case splitFfiSep ':' (strDrop 9 p) of
      [cname, retD, argsD] ->
        emitFfiCall fd dst cname False retD (if strNull argsD then [] else splitFfiSep ',' argsD) ops st
      _ -> badPrim p
  else if strStartsWith "ffi.dyn:" p then
    case splitFfiSep ':' (strDrop 8 p) of
      [retD, argsD] ->
        emitFfiCall fd dst "" True retD (if strNull argsD then [] else splitFfiSep ',' argsD) ops st
      _ -> badPrim p
  else if strEq p "+" then case ops of { [a, b] -> emitBinArith fd dst "add" a b st; _ -> badPrim p }
  else if strEq p "-" then case ops of { [a, b] -> emitBinArith fd dst "sub" a b st; _ -> badPrim p }
  else if strEq p "*" then case ops of { [a, b] -> emitBinArith fd dst "mul" a b st; _ -> badPrim p }
  else if strEq p "neg" then
    case ops of
      [a] -> do
        (va, st1) <- loadScalar fd a st
        storeInstr fd dst (strAppend "sub i64 0, " va) st1
      _ -> badPrim p
  else if strEq p "==" then case ops of { [a, b] -> emitCmp fd dst "eq" a b st; _ -> badPrim p }
  else if strEq p "/=" then case ops of { [a, b] -> emitCmp fd dst "ne" a b st; _ -> badPrim p }
  else if strEq p "<"  then case ops of { [a, b] -> emitCmp fd dst "slt" a b st; _ -> badPrim p }
  else if strEq p "<=" then case ops of { [a, b] -> emitCmp fd dst "sle" a b st; _ -> badPrim p }
  else if strEq p ">"  then case ops of { [a, b] -> emitCmp fd dst "sgt" a b st; _ -> badPrim p }
  else if strEq p ">=" then case ops of { [a, b] -> emitCmp fd dst "sge" a b st; _ -> badPrim p }
  else if strEq p "quot" then case ops of { [a, b] -> emitQuot fd dst a b st; _ -> badPrim p }
  else if strEq p "rem"  then case ops of { [a, b] -> emitRem fd dst a b st; _ -> badPrim p }
  else if strEq p "fast.andI" then case ops of { [a, b] -> emitBinArith fd dst "and" a b st; _ -> badPrim p }
  else if strEq p "fast.orI"  then case ops of { [a, b] -> emitBinArith fd dst "or" a b st; _ -> badPrim p }
  else if strEq p "fast.xorI" then case ops of { [a, b] -> emitBinArith fd dst "xor" a b st; _ -> badPrim p }
  else if strEq p "fast.shlI" then case ops of { [a, b] -> emitShift fd dst "shl" a b st; _ -> badPrim p }
  else if strEq p "fast.shrI" then case ops of { [a, b] -> emitShift fd dst "lshr" a b st; _ -> badPrim p }
  else if strEq p "fast.ashrI" then case ops of { [a, b] -> emitShift fd dst "ashr" a b st; _ -> badPrim p }
  else if strEq p "fast.uquot" then case ops of { [a, b] -> emitUnsignedDivRem fd dst "udiv" a b st; _ -> badPrim p }
  else if strEq p "fast.urem"  then case ops of { [a, b] -> emitUnsignedDivRem fd dst "urem" a b st; _ -> badPrim p }
  else if strEq p "fast.ult"   then case ops of { [a, b] -> emitCmp fd dst "ult" a b st; _ -> badPrim p }
  else if strEq p "fast.ule"   then case ops of { [a, b] -> emitCmp fd dst "ule" a b st; _ -> badPrim p }
  else if strEq p "fast.ugt"   then case ops of { [a, b] -> emitCmp fd dst "ugt" a b st; _ -> badPrim p }
  else if strEq p "fast.uge"   then case ops of { [a, b] -> emitCmp fd dst "uge" a b st; _ -> badPrim p }
  else if strEq p "fast.intIdentity" then
    case ops of
      [a] -> do
        (va, st1) <- loadScalar fd a st
        bindVal fd dst va st1
      _ -> badPrim p
  else if strEq p "fast.f64.toBits" then
    case ops of
      [a] -> do
        (va, st1) <- loadScalar fd a st
        storeInstr fd dst (strConcat ["bitcast double ", va, " to i64"]) st1
      _ -> badPrim p
  else if strEq p "fast.f64.fromBits" then
    case ops of
      [a] -> do
        (va, st1) <- loadScalar fd a st
        storeInstr fd dst (strConcat ["bitcast i64 ", va, " to double"]) st1
      _ -> badPrim p
  else if strEq p "fast.f32.toBits" then
    case ops of
      [a] -> do
        (va, st1) <- loadScalar fd a st
        let (b32, st2) = freshTmp st1
        emitLn fd (strConcat [b32, " = bitcast float ", va, " to i32"])
        storeInstr fd dst (strConcat ["zext i32 ", b32, " to i64"]) st2
      _ -> badPrim p
  else if strEq p "fast.f32.fromBits" then
    case ops of
      [a] -> do
        (va, st1) <- loadScalar fd a st
        let (b32, st2) = freshTmp st1
        emitLn fd (strConcat [b32, " = trunc i64 ", va, " to i32"])
        storeInstr fd dst (strConcat ["bitcast i32 ", b32, " to float"]) st2
      _ -> badPrim p
  else if strEq p "fast.decimalBits" then
    case ops of
      [width, s] -> do
        (bits, st1) <- loadScalar fd width st
        (ptr, len, st2) <- loadStrParts fd s st1
        storeInstr fd dst (strConcat ["call i64 @fast_rt_decimal_bits(i64 ", bits, ", ptr ", ptr, ", i64 ", len, ")"]) st2
      _ -> badPrim p
  else case floatPrim p of
         Just (w, op) -> emitFloatPrim fd dst w op ops st
         Nothing -> emitRtPrim fd dst p ops st

storeInstr :: Int -> MVar -> Str -> EmitState -> IO EmitState
storeInstr fd dst instr st = do
  let (t, st1) = freshTmp st
  emitLn fd (strConcat [t, " = ", instr])
  bindVal fd dst t st1

emitFloatPrim :: Int -> MVar -> FPWidth -> FPOp -> [Operand] -> EmitState -> IO EmitState
emitFloatPrim fd dst w op ops st =
  let ty = llTy (MFloat w)
      rt = strConcat ["@fast_rt_", showMTy (MFloat w), "_"]
      unary prefix suffix a = do
        (v, s) <- loadScalar fd a st
        storeInstr fd dst (strConcat [prefix, v, suffix]) s
      binary instr a b = do
        (x, s1) <- loadScalar fd a st
        (y, s2) <- loadScalar fd b s1
        storeInstr fd dst (strConcat [instr, " ", ty, " ", x, ", ", y]) s2
  in case (op, ops) of
       (FPBinary instr, [a, b]) -> binary instr a b
       (FPCompare predName, [a, b]) -> binary (strAppend "fcmp " predName) a b
       (FPNeg, [a]) -> unary (strConcat ["fneg ", ty, " "]) "" a
       (FPAbs, [a]) -> unary (strConcat ["call ", ty, " @llvm.fabs.", showMTy (MFloat w), "(", ty, " "]) ")" a
       (FPSqrt, [a]) -> unary (strConcat ["call ", ty, " @llvm.sqrt.", showMTy (MFloat w), "(", ty, " "]) ")" a
       (FPFromInt, [a]) -> unary "sitofp i64 " (strAppend " to " ty) a
       (FPConvert, [a]) ->
         let cast = case w of { F32 -> "fptrunc double "; F64 -> "fpext float " }
         in unary cast (strAppend " to " ty) a
       (FPTruncate, [a]) -> unary (strConcat ["call i64 ", rt, "truncate(", ty, " "]) ")" a
       (FPParse, [a]) -> do
         (ptr, len, s) <- loadStrParts fd a st
         storeInstr fd dst (strConcat ["call ", ty, " ", rt, "parse(ptr ", ptr, ", i64 ", len, ")"]) s
       (FPRead, [_]) -> storeInstr fd dst (strConcat ["call ", ty, " ", rt, "read()"]) st
       (FPPrint, [a, _]) -> do
         (v, s) <- loadScalar fd a st
         emitLn fd (strConcat ["call void ", rt, "print(", ty, " ", v, ")"])
         bindUnit fd dst s
       (FPShow, [a]) -> do
         (v, s) <- loadScalar fd a st
         emitLn fd (strConcat ["call void ", rt, "show(ptr ", varPtr dst, ", ", ty, " ", v, ")"])
         return s
       _ -> die "internal error: invalid floating-point primitive operands"

badPrim :: Str -> a
badPrim p = die (strAppend "internal error: unsupported primitive in LLVM backend: " p)

-- Packed views retain their signed span. Negative spans require the
-- original reversed traversal, and zero can denote a linked list.
packedArguments :: Int -> Operand -> EmitState -> IO (Str, EmitState)
packedArguments fd xs st = do
  (view, st1) <- loadScalar fd xs st
  let (base, st2) = freshTmp st1
      (encoded, st3) = freshTmp st2
      (span, st4) = freshTmp st3
  emitLn fd (strConcat [base, " = extractvalue %fast.list ", view, ", 0"])
  emitLn fd (strConcat [encoded, " = extractvalue %fast.list ", view, ", 1"])
  emitLn fd (strConcat [span, " = ashr i64 ", encoded, ", 1"])
  return (strConcat ["ptr ",base,", i64 ",span],st4)

appendSlot :: Int -> MVar -> MVar -> MTy -> Str -> EmitState -> IO (Str, EmitState)
appendSlot fd dst xs ty cap st = do
  let (slot, st1) = freshTmp st
      grow = if usesBuffer st dst then "@fh_list_into(ptr %list.dst, ptr " else "@fh_list_snoc(ptr "
  emitLn fd (strConcat [slot," = call ptr ",grow,varPtr dst,", ptr ",varPtr xs,
                        ", i64 ",llvmStride (llTy ty),", i64 ",cap,")"])
  return (slot, st1)

emitRtPrim :: Int -> MVar -> Str -> [Operand] -> EmitState -> IO EmitState
emitRtPrim fd dst p [a,b] st | strEq p "fast.binarySame" = do
  (x, _, st1) <- loadStrParts fd a st
  (y, _, st2) <- loadStrParts fd b st1
  storeInstr fd dst (strConcat ["icmp eq ptr ", x, ", ", y]) st2
emitRtPrim fd dst p [src,idx,width] st | strEq p "fast.binaryRead" = do
  (base, size, st1) <- loadStrParts fd src st
  (i, st2) <- loadScalar fd idx st1
  (w, st3) <- loadScalar fd width st2
  storeInstr fd dst (strConcat ["call i64 @fast_rt_binary_read(ptr ", base, ", i64 ", size, ", i64 ", i, ", i64 ", w, ")"]) st3
emitRtPrim fd dst p [src,idx,width,value] st | strEq p "fast.binaryWrite" = do
  (base, size, st1) <- loadStrParts fd src st
  (i, st2) <- loadScalar fd idx st1
  (w, st3) <- loadScalar fd width st2
  (v, st4) <- loadScalar fd value st3
  emitLn fd (strConcat ["call void @fast_rt_binary_write(ptr ", base, ", i64 ", size, ", i64 ", i, ", i64 ", w, ", i64 ", v, ")"])
  (buf, st5) <- loadScalar fd src st4
  bindVal fd dst buf st5
emitRtPrim fd dst p ops st | isAtomicPrim p = emitAtomic fd dst (strDrop 12 p) ops st
emitRtPrim fd dst p ops st | isWidePrim p = emitWide fd dst (strDrop 10 p) ops st
emitRtPrim fd dst p [hint, xsOp, x] st | strEq p "fast.listSnoc" = do
  (cap, st1) <- loadScalar fd hint st
  let stride = llvmStride (llTy (operandMTy x))
  case xsOp of
    OVar xs -> do
      (slot, st2) <- appendSlot fd dst xs (operandMTy x) cap st1
      emitStoreAnyOp fd (operandMTy x) x slot st2
    _ -> do
      (vxs, st2) <- loadScalar fd xsOp st1
      -- Both snoc paths read the entire input before updating the result.
      -- Reuse the fixed destination slot even when this site is in a loop.
      let (slot, st3) = freshTmp st2
      emitLn fd (strConcat ["store %fast.list ", vxs, ", ptr ", varPtr dst])
      emitLn fd (strConcat [slot, " = call ptr @fh_list_snoc(ptr ", varPtr dst, ", ptr ", varPtr dst, ", i64 ", stride, ", i64 ", cap, ")"])
      emitStoreAnyOp fd (operandMTy x) x slot st3
emitRtPrim fd dst p [xs] st | strEq p "fast.listReverse" =
  let i = case operandMTy xs of { MList k -> k; _ -> 0 }
      stride = llvmStride (llTy (listElemTy st i))
  in do
    (view, st1) <- loadScalar fd xs st
    storeInstr fd dst (strConcat ["call %fast.list @fh_list_reverse(%fast.list ", view, ", i64 ", stride, ")"]) st1
emitRtPrim fd dst p [a, b] st | strEq p "fast.listAppend" =
  let i = case operandMTy a of { MList k -> k; _ -> 0 }
      stride = llvmStride (llTy (listElemTy st i))
  in do
    (va, st1) <- loadScalar fd a st
    (vb, st2) <- loadScalar fd b st1
    storeInstr fd dst (strConcat ["call %fast.list @fh_list_append(%fast.list ", va, ", %fast.list ", vb, ", i64 ", stride, ")"]) st2
emitRtPrim fd dst p [xss] st | strEq p "fast.listConcat" =
  let i = case mvTy dst of { MList k -> k; _ -> 0 }
      stride = llvmStride (llTy (listElemTy st i))
  in case xss of
       OVar v -> do
         emitLn fd (strConcat ["call void @fast_rt_list_concat(ptr ", varPtr dst, ", ptr ", varPtr v, ", i64 ", stride, ")"])
         return st
       _ -> badPrim p
emitRtPrim fd dst p ops st | strEq p "fast.listConcatN" =
  let i = case mvTy dst of { MList k -> k; _ -> 0 }
      stride = llvmStride (llTy (listElemTy st i))
      k = length ops
      storeParts [] stP = return stP
      storeParts ((idx, op):rs) stP = do
        (v, stP1) <- loadScalar fd op stP
        let (ep, stP2) = freshTmp stP1
        emitLn fd (strConcat [ep, " = getelementptr inbounds %fast.list, ptr %concat_buf, i64 ", showInt idx])
        emitLn fd (strConcat ["store %fast.list ", v, ", ptr ", ep])
        storeParts rs stP2
  in do
    st1 <- storeParts (zipIdx ops) st
    emitLn fd (strConcat ["call void @fast_rt_list_concat_n(ptr ", varPtr dst, ", ptr %concat_buf, i64 ", showInt k, ", i64 ", stride, ")"])
    return st1
emitRtPrim fd dst p [xs, off, len] st | strEq p "fast.listSlice" =
  let i = case operandMTy xs of { MList k -> k; _ -> 0 }
      stride = llvmStride (llTy (listElemTy st i))
  in do
    (vxs, st1) <- loadScalar fd xs st
    (vo, st2)  <- loadScalar fd off st1
    (vl, st3)  <- loadScalar fd len st2
    storeInstr fd dst (strConcat ["call %fast.list @fh_list_slice(%fast.list ", vxs, ", i64 ", vo, ", i64 ", vl, ", i64 ", stride, ")"]) st3
emitRtPrim fd dst p [n] st | strEq p "fast.listAlloc" =
  let i = case mvTy dst of { MList k -> k; _ -> 0 }
      stride = llvmStride (llTy (listElemTy st i))
      Memory _ _ _ plans = esMemory st
  in case (n,smLookup (mvName dst) plans) of
       (OInt size,Just (PackedPlacement name _)) -> do
         -- No header-reading operation is allowed on these private views.
         let (head,st1) = freshTmp st
         emitLn fd (strConcat [head," = insertvalue %fast.list poison, ptr %packed_",sanitizeId name,", 0"])
         storeInstr fd dst (strConcat ["insertvalue %fast.list ",head,", i64 ",showInt (size*2+1),", 1"]) st1
       (_,Nothing) -> do
         (vn, st1) <- loadScalar fd n st
         storeInstr fd dst (strConcat ["call %fast.list @fh_list_alloc(i64 ", vn, ", i64 ", stride, ")"]) st1
       _ -> die "internal error: inconsistent list placement"
emitRtPrim fd dst p [xs, idx, x] st | strEq p "fast.listPoke" = do
  (view, st1) <- loadScalar fd xs st
  (vi, st2)   <- loadScalar fd idx st1
  let et = llTy (operandMTy x)
      (slot, st3) = freshTmp st2
  emitLn fd (strConcat [slot, " = call ptr @fh_packed_at(%fast.list ", view, ", i64 ", vi, ", i64 ", llvmStride et, ")"])
  st4 <- emitStoreAnyOp fd (operandMTy x) x slot st3
  bindVal fd dst view st4
emitRtPrim fd dst p [a, b] st | strEq p "fast.umulHigh" = do
  (x, st1) <- loadScalar fd a st
  (y, st2) <- loadScalar fd b st1
  let (u, st3) = freshTmp st2
      (v, st4) = freshTmp st3
      (product, st5) = freshTmp st4
      (hi, st6) = freshTmp st5
  emitLn fd (strConcat [u, " = zext i64 ", x, " to i128"])
  emitLn fd (strConcat [v, " = zext i64 ", y, " to i128"])
  emitLn fd (strConcat [product, " = mul i128 ", u, ", ", v])
  emitLn fd (strConcat [hi, " = lshr i128 ", product, ", 64"])
  storeInstr fd dst (strConcat ["trunc i128 ", hi, " to i64"]) st6
emitRtPrim fd dst p [mode, src] st | strEq p "fast.base64" = do
  (kind, st1) <- loadScalar fd mode st
  (base, size, st2) <- loadStrParts fd src st1
  emitLn fd (strConcat ["call void @fast_rt_base64(ptr ", varPtr dst, ", i64 ", kind,
                        ", ptr ", base, ", i64 ", size, ")"])
  return st2
emitRtPrim fd dst p [mode,dim,bits,limit,r,c,v,b] st | strEq p "fast.sparseF64" = do
  let parts op prev = do
        (view, s) <- loadScalar fd op prev
        let (ptr, s1) = freshTmp s
            (span, s2) = freshTmp s1
        emitLn fd (strConcat [ptr, " = extractvalue %fast.list ", view, ", 0"])
        emitLn fd (strConcat [span, " = extractvalue %fast.list ", view, ", 1"])
        return (strConcat [", ptr ", ptr, ", i64 ", span], s2)
  (kind, st1) <- loadScalar fd mode st
  (n, st2) <- loadScalar fd dim st1
  (arg, st3) <- loadScalar fd bits st2
  (cap, st4) <- loadScalar fd limit st3
  (rows, st5) <- parts r st4
  (cols, st6) <- parts c st5
  (values, st7) <- parts v st6
  (rhs, st8) <- parts b st7
  emitLn fd (strConcat ["call void @fast_rt_sparse_f64(ptr ", varPtr dst, ", i64 ", kind,
                        ", i64 ", n, ", i64 ", arg, ", i64 ", cap, rows, cols, values, rhs, ")"])
  return st8
emitRtPrim fd dst p [rows,cols,tol,sweeps,a] st | strEq p "fast.jacobiF64" || strEq p "fast.schurF64" = do
  (m, st1) <- loadScalar fd rows st
  (n, st2) <- loadScalar fd cols st1
  (eps, st3) <- loadScalar fd tol st2
  (limit, st4) <- loadScalar fd sweeps st3
  (ap, al, st5) <- loadStrParts fd a st4
  let target = if strEq p "fast.schurF64" then "schur_f64" else "jacobi_f64"
  emitLn fd (strConcat ["call void @fast_rt_", target, "(ptr ", varPtr dst, ", i64 ", m,
                        ", i64 ", n, ", i64 ", eps, ", i64 ", limit,
                        ", ptr ", ap, ", i64 ", al, ")"])
  return st5
emitRtPrim fd dst p [mode,out,a,b,_] st | strEq p "fast.mediaInto" = do
  (kind, st1) <- loadScalar fd mode st
  (dp, dl, st2) <- loadStrParts fd out st1
  (ap, al, st3) <- loadStrParts fd a st2
  (bp, bl, st4) <- loadStrParts fd b st3
  storeInstr fd dst (strConcat ["call i64 @fast_rt_media_into(i64 ", kind, ", ptr ", dp,
                                ", i64 ", dl, ", ptr ", ap, ", i64 ", al, ", ptr ", bp, ", i64 ", bl, ")"]) st4
emitRtPrim fd dst p [mode,a,b] st | strEq p "fast.mediaKernel" = do
  (kind, st1) <- loadScalar fd mode st
  (ap, al, st2) <- loadStrParts fd a st1
  (bp, bl, st3) <- loadStrParts fd b st2
  emitLn fd (strConcat ["call void @fast_rt_media_kernel(ptr ", varPtr dst, ", i64 ", kind,
                        ", ptr ", ap, ", i64 ", al, ", ptr ", bp, ", i64 ", bl, ")"])
  return st3
emitRtPrim fd dst p [mode,rows,inner,cols,a,b] st | strEq p "fast.matmulF64" = do
  (kind, st1) <- loadScalar fd mode st
  (m, st2) <- loadScalar fd rows st1
  (k, st3) <- loadScalar fd inner st2
  (n, st4) <- loadScalar fd cols st3
  (ap, al, st5) <- loadStrParts fd a st4
  (bp, bl, st6) <- loadStrParts fd b st5
  emitLn fd (strConcat ["call void @fast_rt_matmul_f64(ptr ", varPtr dst, ", i64 ", kind,
                        ", i64 ", m, ", i64 ", k, ", i64 ", n,
                        ", ptr ", ap, ", i64 ", al, ", ptr ", bp, ", i64 ", bl, ")"])
  return st6
emitRtPrim fd dst p [key,names,src] st | strEq p "fast.jsonColumns" = do
  (kp, kl, st1) <- loadStrParts fd key st
  (np, nl, st2) <- loadStrParts fd names st1
  (sp, sl, st3) <- loadStrParts fd src st2
  emitLn fd (strConcat ["call void @fast_rt_json_columns(ptr ", varPtr dst,
                        ", ptr ", kp, ", i64 ", kl, ", ptr ", np, ", i64 ", nl,
                        ", ptr ", sp, ", i64 ", sl, ")"])
  return st3
emitRtPrim fd dst p [mode, src] st | elemStr p ["fast.sha2Str","fast.sha2Chunks","fast.sha2Bytes"] = do
  (kind, st1) <- loadScalar fd mode st
  (base, size, st2) <- if strEq p "fast.sha2Str" then loadStrParts fd src st1
    else do
      (view, st3) <- loadScalar fd src st1
      let (ptr, st4) = freshTmp st3
          (span, st5) = freshTmp st4
      emitLn fd (strConcat [ptr, " = extractvalue %fast.list ", view, ", 0"])
      emitLn fd (strConcat [span, " = extractvalue %fast.list ", view, ", 1"])
      return (ptr, span, st5)
  let suffix = if strEq p "fast.sha2Str" then "str" else if strEq p "fast.sha2Chunks" then "chunks" else "bytes"
  emitLn fd (strConcat ["call void @fast_rt_sha2_", suffix, "(ptr ", varPtr dst, ", i64 ", kind,
                        ", ptr ", base, ", i64 ", size, ")"])
  return st2
emitRtPrim fd dst p [s] st | strEq p "fast.strToChars" = do
  (sp, sl, st1) <- loadStrParts fd s st
  emitLn fd (strConcat ["call void @fast_rt_str_to_chars(ptr ", varPtr dst, ", ptr ", sp, ", i64 ", sl, ")"])
  return st1
emitRtPrim fd dst p [xs] st | strEq p "fast.strFromChars" =
  case xs of
    OStrList _ s -> emitStoreAnyOp fd MStr (OStr s) (varPtr dst) st
    OVar v -> do
      emitLn fd (strConcat ["call void @fast_rt_str_from_chars(ptr ", varPtr dst, ", ptr ", varPtr v, ")"])
      return st
    _ -> badPrim p
emitRtPrim fd dst p [c, x, y] st | strEq p "fast.selectInt" = do
  (cond, s1) <- loadScalar fd c st
  (a, s2) <- loadScalar fd x s1
  (b, s3) <- loadScalar fd y s2
  storeInstr fd dst (strConcat ["select i1 ",cond,", i64 ",a,", i64 ",b]) s3
emitRtPrim fd dst p [stride] st | strEq p "fast.blockRows" = do
  (n, st1) <- loadScalar fd stride st
  storeInstr fd dst (strConcat ["call i64 @fast_rt_block_rows(i64 ",n,")"]) st1
emitRtPrim fd dst p (xs:ys:zs:args) st | strEq p "fast.tryZipInt" || strEq p "fast.tryAffineInt" = do
  (x, s1) <- packedArguments fd xs st
  (y, s2) <- packedArguments fd ys s1
  (z, s3) <- packedArguments fd zs s2
  let loadArgs [] s = pure ([],s)
      loadArgs (a:rest) s = do
        (b, next) <- loadScalar fd a s
        (more, end) <- loadArgs rest next
        pure (", i64 ":b:more,end)
      fn = if strEq p "fast.tryZipInt" then "zip" else "affine"
  (tailArgs, s4) <- loadArgs args s3
  storeInstr fd dst (strConcat (["call i64 @fast_rt_try_",fn,"_int(",x,", ",y,", ",z] ++ tailArgs ++ [")"])) s4
emitRtPrim fd dst p [xs, op] st | strEq p "fast.reduceInt" = do
  (args, st1) <- packedArguments fd xs st
  (kind, st2) <- loadScalar fd op st1
  storeInstr fd dst (strConcat ["call i64 @fast_rt_reduce_int(",args,", i64 ",kind,")"]) st2
-- Internal to splitReduction. Its signed span guard proves forward
-- traversal and the complete group bound before this address is formed.
emitRtPrim fd dst p [xs, i] st | strEq p "fast.packedAtForward" = do
  (view, st1) <- loadScalar fd xs st
  (index, st2) <- loadScalar fd i st1
  let (base, st3) = freshTmp st2
      (slot, st4) = freshTmp st3
  emitLn fd (strConcat [base, " = extractvalue %fast.list ", view, ", 0"])
  emitLn fd (strConcat [slot, " = getelementptr inbounds i64, ptr ", base, ", i64 ", index])
  storeInstr fd dst (strConcat ["load i64, ptr ",slot]) st4
emitRtPrim fd dst p [xs, i] st | strEq p "fast.packedAt" || strEq p "fast.packedAtKnown" = do
  (view, st1) <- loadScalar fd xs st
  (index, st2) <- loadScalar fd i st1
  let et = llTy (mvTy dst)
      (slot, st3) = freshTmp st2
      fn = if strEq p "fast.packedAt" then "@fh_packed_at" else "@fh_packed_known"
  emitLn fd (strConcat [slot, " = call ptr ",fn,"(%fast.list ", view, ", i64 ", index, ", i64 ", llvmStride et, ")"])
  storeInstr fd dst (strConcat ["load ", et, ", ptr ", slot, wideAlign (mvTy dst)]) st3
emitRtPrim fd dst p [xs] st | strEq p "fast.listSpan" = do
  (view, st1) <- loadScalar fd xs st
  let (span, st2) = freshTmp st1
  emitLn fd (strConcat [span, " = extractvalue %fast.list ", view, ", 1"])
  storeInstr fd dst (strConcat ["ashr i64 ", span, ", 1"]) st2
emitStrEqLitBytes :: Int -> Str -> Str -> Int -> EmitState -> IO (Str, EmitState)
emitStrEqLitBytes fd ptr lit i st = do
  let n = strLen lit
      ch = ord (strAt lit i)
      (bp, st1) = freshTmp st
      (bv, st2) = freshTmp st1
      (eq, st3) = freshTmp st2
  if i == 0 then emitLn fd (strConcat [bv, " = load i8, ptr ", ptr])
  else do
    emitLn fd (strConcat [bp, " = getelementptr inbounds i8, ptr ", ptr, ", i64 ", showInt i])
    emitLn fd (strConcat [bv, " = load i8, ptr ", bp])
  emitLn fd (strConcat [eq, " = icmp eq i8 ", bv, ", ", showInt ch])
  if i + 1 >= n then return (eq, st3)
  else do
    (restEq, st4) <- emitStrEqLitBytes fd ptr lit (i + 1) st3
    let (both, st5) = freshTmp st4
    emitLn fd (strConcat [both, " = and i1 ", eq, ", ", restEq])
    return (both, st5)

emitStrEq :: Int -> MVar -> Operand -> Operand -> EmitState -> IO EmitState
emitStrEq fd dst a0 b0 st0 =
  let (a, b) = case (a0, b0) of
                 (OStr _, OStr _) -> (a0, b0)
                 (OStr _, _)      -> (b0, a0)
                 _                -> (a0, b0)
  in case (a, b) of
       (OStr sa, OStr sb) ->
         bindVal fd dst (if strEq sa sb then "true" else "false") st0
       (_, OStr lit) -> do
         (ap, al, st1) <- loadStrParts fd a st0
         let n = strLen lit
         if n == 0 then
           storeInstr fd dst (strConcat ["icmp eq i64 ", al, ", 0"]) st1
         else do
           let curLbl = esCurLbl st1
               (lenOk, st2) = freshTmp st1
               (lCmp,  st3) = freshLabel "seq_c" st2
               (lDone, st4) = freshLabel "seq_d" st3
           emitLn fd (strConcat [lenOk, " = icmp eq i64 ", al, ", ", showInt n])
           emitLn fd (strConcat ["br i1 ", lenOk, ", label %", lCmp, ", label %", lDone])
           stC0 <- emitLbl fd lCmp st4
           (eqVal, stC1) <-
             if n <= 8 then emitStrEqLitBytes fd ap lit 0 stC0
             else do
               let ((sym, _), s1) = internStrLit lit stC0
                   (r8, s2) = freshTmp s1
                   (eb, s3) = freshTmp s2
               emitLn fd (strConcat [r8, " = call i8 @fast_rt_str_eq(ptr ", ap, ", i64 ", al, ", ptr ", sym, ", i64 ", showInt n, ")"])
               emitLn fd (strConcat [eb, " = icmp ne i8 ", r8, ", 0"])
               return (eb, s3)
           emitLn fd (strAppend "br label %" lDone)
           stD <- emitLbl fd lDone stC1
           storeInstr fd dst (strConcat ["phi i1 [ false, %", curLbl, " ], [ ", eqVal, ", %", lCmp, " ]"]) stD
       _ -> do
         (ap, al, st1) <- loadStrParts fd a st0
         (bp, bl, st2) <- loadStrParts fd b st1
         let curLbl = esCurLbl st2
             (lenOk, st3) = freshTmp st2
             (ptrEq, st4) = freshTmp st3
             (lPtr,  st5) = freshLabel "seq_p" st4
             (lCmp,  st6) = freshLabel "seq_c" st5
             (lDone, st7) = freshLabel "seq_d" st6
         emitLn fd (strConcat [lenOk, " = icmp eq i64 ", al, ", ", bl])
         emitLn fd (strConcat ["br i1 ", lenOk, ", label %", lPtr, ", label %", lDone])
         stP <- emitLbl fd lPtr st7
         emitLn fd (strConcat [ptrEq, " = icmp eq ptr ", ap, ", ", bp])
         emitLn fd (strConcat ["br i1 ", ptrEq, ", label %", lDone, ", label %", lCmp])
         stC0 <- emitLbl fd lCmp stP
         let (r8, stC1) = freshTmp stC0
             (eb, stC2) = freshTmp stC1
         emitLn fd (strConcat [r8, " = call i8 @fast_rt_str_eq(ptr ", ap, ", i64 ", al, ", ptr ", bp, ", i64 ", bl, ")"])
         emitLn fd (strConcat [eb, " = icmp ne i8 ", r8, ", 0"])
         emitLn fd (strAppend "br label %" lDone)
         stD <- emitLbl fd lDone stC2
         storeInstr fd dst (strConcat ["phi i1 [ false, %", curLbl, " ], [ true, %", lPtr, " ], [ ", eb, ", %", lCmp, " ]"]) stD

emitRtPrim fd dst p ops st =
  if strEq p "fast.strLen" then
    case ops of
      [s] -> do
        (_, l, st1) <- loadStrParts fd s st
        bindVal fd dst l st1
      _ -> badPrim p
  else if strEq p "fast.mask32" then
    case ops of
      [s, i, v, m] -> do
        (sp, sl, st1) <- loadStrParts fd s st
        (off, st2) <- loadScalar fd i st1
        (val, st3) <- loadScalar fd v st2
        (mask, st4) <- loadScalar fd m st3
        storeInstr fd dst (strConcat ["call i64 @fh_mask32(ptr ", sp, ", i64 ", sl, ", i64 ", off,
                                      ", i64 ", val, ", i64 ", mask, ")"]) st4
      _ -> badPrim p
  else if elemStr p ["fast.ctpop", "fast.cttz", "fast.ctlz"] then
    case ops of
      [a] -> do
        (v, st1) <- loadScalar fd a st
        let extra = if strEq p "fast.ctpop" then "" else ", i1 false"
        storeInstr fd dst (strConcat ["call i64 @llvm.", strDrop 5 p, ".i64(i64 ", v, extra, ")"]) st1
      _ -> badPrim p
  else if strEq p "fast.strAtKnown" then
    case ops of
      [s,idx] -> do
        (sp,_,st1) <- loadStrParts fd s st
        (vi,st2) <- loadScalar fd idx st1
        let (bp,st3) = freshTmp st2
            (bv,st4) = freshTmp st3
        emitLn fd (strConcat [bp, " = getelementptr inbounds i8, ptr ",sp,", i64 ",vi])
        emitLn fd (strConcat [bv, " = load i8, ptr ",bp])
        storeInstr fd dst (strConcat ["zext i8 ",bv," to i64"]) st4
      _ -> badPrim p
  else if strEq p "fast.strAt" then
    case ops of
      [s, idx] -> do
        (sp, sl, st1) <- loadStrParts fd s st
        (vi, st2)     <- loadScalar fd idx st1
        let (oob, st3) = freshTmp st2
            (lBad, st4) = freshLabel "strat_oob" st3
            (lOk,  st5) = freshLabel "strat_ok" st4
            (sym,  st6) = internMsg "strAt: index out of bounds" st5
            (bp,   st7) = freshTmp st6
            (bv,   st8) = freshTmp st7
            (badLen, st9) = freshTmp st8
            (badIdx, st10) = freshTmp st9
        emitLn fd (strConcat [badLen, " = icmp slt i64 ", sl, ", 0"])
        emitLn fd (strConcat [badIdx, " = icmp uge i64 ", vi, ", ", sl])
        emitLn fd (strConcat [oob, " = or i1 ", badLen, ", ", badIdx])
        emitLn fd (strConcat ["br i1 ", oob, ", label %", lBad, ", label %", lOk])
        stB <- emitLbl fd lBad st10
        emitLn fd (strConcat ["call void @fast_rt_panic(ptr ", sym, ")"])
        emitLn fd "unreachable"
        stO <- emitLbl fd lOk stB
        emitLn fd (strConcat [bp, " = getelementptr inbounds i8, ptr ", sp, ", i64 ", vi])
        emitLn fd (strConcat [bv, " = load i8, ptr ", bp])
        storeInstr fd dst (strConcat ["zext i8 ", bv, " to i64"]) stO
      _ -> badPrim p
  else if strEq p "fast.strSlice" then
    case ops of
      [s, off, len] -> do
        (sp, sl, st1) <- loadStrParts fd s st
        (vo, st2)     <- loadScalar fd off st1
        (vl, st3)     <- loadScalar fd len st2
        let (ok1, st4)  = freshTmp st3
            (rem1, st5) = freshTmp st4
            (ok2, st6)  = freshTmp st5
            (ok,  st7)  = freshTmp st6
            (lBad, st8) = freshLabel "slice_oob" st7
            (lOk,  st9) = freshLabel "slice_ok" st8
            (sym, st10) = internMsg "strSlice: bounds out of range" st9
            (np,  st11) = freshTmp st10
            (v0,  st12) = freshTmp st11
            (v1,  st13) = freshTmp st12
            (lenOK, st14) = freshTmp st13
            (offOK, st15) = freshTmp st14
        emitLn fd (strConcat [lenOK, " = icmp sge i64 ", sl, ", 0"])
        emitLn fd (strConcat [offOK, " = icmp ule i64 ", vo, ", ", sl])
        emitLn fd (strConcat [ok1, " = and i1 ", lenOK, ", ", offOK])
        emitLn fd (strConcat [rem1, " = sub i64 ", sl, ", ", vo])
        emitLn fd (strConcat [ok2, " = icmp ule i64 ", vl, ", ", rem1])
        emitLn fd (strConcat [ok, " = and i1 ", ok1, ", ", ok2])
        emitLn fd (strConcat ["br i1 ", ok, ", label %", lOk, ", label %", lBad])
        stB <- emitLbl fd lBad st15
        emitLn fd (strConcat ["call void @fast_rt_panic(ptr ", sym, ")"])
        emitLn fd "unreachable"
        stO <- emitLbl fd lOk stB
        emitLn fd (strConcat [np, " = getelementptr inbounds i8, ptr ", sp, ", i64 ", vo])
        emitLn fd (strConcat [v0, " = insertvalue { ptr, i64 } poison, ptr ", np, ", 0"])
        emitLn fd (strConcat [v1, " = insertvalue { ptr, i64 } ", v0, ", i64 ", vl, ", 1"])
        bindVal fd dst v1 stO
      _ -> badPrim p
  else if strEq p "fast.strEq" then
    case ops of
      [a, b] -> emitStrEq fd dst a b st
      _ -> badPrim p
  else if strEq p "fast.strCmp" || strEq p "fast.strAppend" then
    case ops of
      [a, b] -> do
        (ap, al, st1) <- loadStrParts fd a st
        (bp, bl, st2) <- loadStrParts fd b st1
        let args = strConcat ["ptr ", ap, ", i64 ", al, ", ptr ", bp, ", i64 ", bl]
        if strEq p "fast.strCmp" then storeInstr fd dst (strConcat ["call i64 @fast_rt_str_cmp(", args, ")"]) st2
        else do
          emitLn fd (strConcat ["call void @fast_rt_str_append(ptr ", varPtr dst, ", ", args, ")"])
          return st2
      _ -> badPrim p
  else if strEq p "fast.showInt" || strEq p "fast.strAlloc" then
    case ops of
      [n] -> do
        (vn, st1) <- loadScalar fd n st
        let fn = if strEq p "fast.showInt" then "@fast_rt_show_int" else "@fast_rt_str_alloc"
        emitLn fd (strConcat ["call void ", fn, "(ptr ", varPtr dst, ", i64 ", vn, ")"])
        return st1
      _ -> badPrim p
  else if strEq p "fast.strPoke" then
    case ops of
      [s, idx, ch] -> do
        (sv, st1) <- loadScalar fd s st
        let (sp, st2) = freshTmp st1
            (sl, st3) = freshTmp st2
        emitLn fd (strConcat [sp, " = extractvalue { ptr, i64 } ", sv, ", 0"])
        emitLn fd (strConcat [sl, " = extractvalue { ptr, i64 } ", sv, ", 1"])
        (vi, st4) <- loadScalar fd idx st3
        (vc, st5) <- loadScalar fd ch st4
        emitLn fd (strConcat ["call void @fast_rt_str_poke(ptr ", sp, ", i64 ", sl, ", i64 ", vi, ", i64 ", vc, ")"])
        bindVal fd dst sv st5
      _ -> badPrim p
  else if strEq p "fast.strCopy" then
    case ops of
      [d, off, s] -> do
        (dv, st1) <- loadScalar fd d st
        let (dp, st2) = freshTmp st1
            (dl, st3) = freshTmp st2
        emitLn fd (strConcat [dp, " = extractvalue { ptr, i64 } ", dv, ", 0"])
        emitLn fd (strConcat [dl, " = extractvalue { ptr, i64 } ", dv, ", 1"])
        (vo, st4)     <- loadScalar fd off st3
        (sp, sl, st5) <- loadStrParts fd s st4
        emitLn fd (strConcat ["call void @fast_rt_str_copy(ptr ", dp, ", i64 ", dl, ", i64 ", vo, ", ptr ", sp, ", i64 ", sl, ")"])
        bindVal fd dst dv st5
      _ -> badPrim p
  else emitIoAndRefPrim fd dst p ops st

emitBool8Call :: Int -> MVar -> Str -> Str -> EmitState -> IO EmitState
emitBool8Call fd dst fn args st = do
  let (r8, st1) = freshTmp st
  emitLn fd (strConcat [r8, " = call i8 ", fn, "(", args, ")"])
  storeInstr fd dst (strConcat ["icmp ne i8 ", r8, ", 0"]) st1

emitUnitCall :: Int -> MVar -> Str -> Str -> EmitState -> IO EmitState
emitUnitCall fd dst fn args st = do
  emitLn fd (strConcat ["call void ", fn, "(", args, ")"])
  bindUnit fd dst st

emitIoAndRefPrim :: Int -> MVar -> Str -> [Operand] -> EmitState -> IO EmitState
emitIoAndRefPrim fd dst p ops st =
  case ops of
    [n,a,b,c,d,_] | strEq p "fast.channelBatch" -> do
      (args, st1) <- emitCallArgs fd [n,a,b,c,d] st
      storeInstr fd dst (strConcat ["call i64 @fast_rt_channel_batch(", strJoin ", " args, ")"]) st1
    [x, _] | strEq p "fast.channelLane" -> do
      (v, st1) <- loadScalar fd x st
      storeInstr fd dst (strConcat ["call i64 @fast_rt_channel_lane(i64 ", v, ")"]) st1
    [x, _] | strEq p "fast.channelSend" -> do
      (v, st1) <- loadScalar fd x st
      storeInstr fd dst (strConcat ["call i64 @fast_rt_channel_send(i64 ", v, ")"]) st1
    [_] | strEq p "fast.channelReceive" -> storeInstr fd dst "call i64 @fast_rt_channel_receive()" st
    [_] | strEq p "fast.channelReceived" -> storeInstr fd dst "call i64 @fast_rt_channel_received()" st
    [_] | strEq p "fast.readInt"      -> storeInstr fd dst "call i64 @fast_rt_read_int()" st
    [_] | strEq p "fast.argCount"     -> storeInstr fd dst "call i64 @fast_rt_arg_count()" st
    [_] | strEq p "fast.hostPlatform" -> storeInstr fd dst "call i64 @fast_rt_host_platform()" st
    [_] | strEq p "fast.procRun"      -> storeInstr fd dst "call i64 @fast_rt_proc_run()" st
    [_] | strEq p "fast.getErrno"     -> storeInstr fd dst "call i64 @fast_rt_get_errno()" st
    [_] | strEq p "fast.ioErrKind"    -> storeInstr fd dst "call i64 @fast_rt_io_err_kind()" st
    [_] | strEq p "fast.ioErrHandle"  -> storeInstr fd dst "call i64 @fast_rt_io_err_handle()" st
    [_] | strEq p "fast.ioHasErr"     -> do
      let (fv, st1) = freshTmp st
      emitLn fd (strConcat [fv, " = load i8, ptr @fast_rt_io_err_flag"])
      storeInstr fd dst (strConcat ["icmp ne i8 ", fv, ", 0"]) st1
    [_] | strEq p "fast.ioZero" || strEq p "fast.zeroVal" ->
      if isScalarMTy (mvTy dst) then bindVal fd dst (llZeroScalarVal (mvTy dst)) st
      else do
        emitLn fd (strConcat ["store ", llZeroVal (mvTy dst), ", ptr ", varPtr dst])
        return st
    [refOp] | strEq p "fast.refToAddr" -> do
      (rp, st1) <- loadScalar fd refOp st
      storeInstr fd dst (strConcat ["ptrtoint ptr ", rp, " to i64"]) st1
    [addrOp] | strEq p "fast.addrToRef" -> do
      (va, st1) <- loadScalar fd addrOp st
      storeInstr fd dst (strConcat ["inttoptr i64 ", va, " to ptr"]) st1
    [_] | strEq p "fast.ioErrLoc" || strEq p "fast.ioErrMsg" || strEq p "fast.ioErrFile" -> do
      let fn = if strEq p "fast.ioErrLoc" then "@fast_rt_io_err_loc"
               else if strEq p "fast.ioErrMsg" then "@fast_rt_io_err_msg"
               else "@fast_rt_io_err_file"
      emitLn fd (strConcat ["call void ", fn, "(ptr ", varPtr dst, ")"])
      return st
    [_] | strEq p "fast.flush"        -> emitUnitCall fd dst "@fast_rt_flush" "" st
    [_] | strEq p "fast.procReset"    -> emitUnitCall fd dst "@fast_rt_proc_reset" "" st
    [_] | strEq p "fast.ioTryEnter"   -> emitUnitCall fd dst "@fast_rt_io_try_enter" "" st
    [_] | strEq p "fast.ioTryExit"    -> emitUnitCall fd dst "@fast_rt_io_try_exit" "" st
    [_] | strEq p "fast.ioClearErr"   -> emitUnitCall fd dst "@fast_rt_io_clear_err" "" st
    [a, _] | strEq p "fast.printInt" || strEq p "fast.close" || strEq p "fast.hFlush" || strEq p "fast.setErrno" -> do
      (va, st1) <- loadScalar fd a st
      let fn = if strEq p "fast.printInt" then "@fast_rt_print_int"
               else if strEq p "fast.close" then "@fast_rt_close"
               else if strEq p "fast.hFlush" then "@fast_rt_h_flush"
               else "@fast_rt_set_errno"
      emitUnitCall fd dst fn (strAppend "i64 " va) st1
    [a, _] | strEq p "fast.hGetChar" || strEq p "fast.hLookAhead" || strEq p "fast.hTell" ||
             strEq p "fast.hFileSize" || strEq p "fast.hGetBuf" || strEq p "fast.cstrLen" -> do
      (va, st1) <- loadScalar fd a st
      let fn = if strEq p "fast.hGetChar" then "@fast_rt_h_get_char"
               else if strEq p "fast.hLookAhead" then "@fast_rt_h_lookahead"
               else if strEq p "fast.hTell" then "@fast_rt_h_tell"
               else if strEq p "fast.hFileSize" then "@fast_rt_h_file_size"
               else if strEq p "fast.hGetBuf" then "@fast_rt_h_get_buf"
               else "@fast_rt_cstr_len"
      storeInstr fd dst (strConcat ["call i64 ", fn, "(i64 ", va, ")"]) st1
    [a, _] | strEq p "fast.allocaBytes" -> do
      (va, st1) <- loadScalar fd a st
      let (ptr, st2) = freshTmp st1
      emitLn fd (strConcat [ptr, " = call ptr @fh_alloc(i64 ", va, ")"])
      storeInstr fd dst (strConcat ["ptrtoint ptr ", ptr, " to i64"]) st2
    [a, _] | strEq p "fast.hIsEOF" || strEq p "fast.hIsSeekable" || strEq p "fast.hIsOpen" ||
             strEq p "fast.hIsReadable" || strEq p "fast.hIsWritable" -> do
      (va, st1) <- loadScalar fd a st
      let fn = if strEq p "fast.hIsEOF" then "@fast_rt_h_is_eof"
               else if strEq p "fast.hIsSeekable" then "@fast_rt_h_is_seekable"
               else if strEq p "fast.hIsOpen" then "@fast_rt_h_is_open"
               else if strEq p "fast.hIsReadable" then "@fast_rt_h_is_readable"
               else "@fast_rt_h_is_writable"
      emitBool8Call fd dst fn (strAppend "i64 " va) st1
    [a, _] | strEq p "fast.argAt" || strEq p "fast.hGetLine" || strEq p "fast.hGetContents" -> do
      (va, st1) <- loadScalar fd a st
      let fn = if strEq p "fast.argAt" then "@fast_rt_arg_at"
               else if strEq p "fast.hGetLine" then "@fast_rt_h_get_line"
               else "@fast_rt_h_get_contents"
      emitLn fd (strConcat ["call void ", fn, "(ptr ", varPtr dst, ", i64 ", va, ")"])
      return st1
    [a, _] | strEq p "fast.peekI8" || strEq p "fast.peekI16" || strEq p "fast.peekI32" || strEq p "fast.peekI64" ||
             strEq p "fast.peekU8" || strEq p "fast.peekU16" || strEq p "fast.peekU32" ||
             strEq p "fast.peekF32" || strEq p "fast.peekF64" -> do
      (va, st1) <- loadScalar fd a st
      let (ptr, st2) = freshTmp st1
      emitLn fd (strConcat [ptr, " = inttoptr i64 ", va, " to ptr"])
      if strEq p "fast.peekI64" then storeInstr fd dst (strConcat ["load i64, ptr ", ptr]) st2
      else if strEq p "fast.peekF32" then storeInstr fd dst (strConcat ["load float, ptr ", ptr]) st2
      else if strEq p "fast.peekF64" then storeInstr fd dst (strConcat ["load double, ptr ", ptr]) st2
      else do
        let (lt, ext) =
              if strEq p "fast.peekI8"  then ("i8",  "sext")
              else if strEq p "fast.peekI16" then ("i16", "sext")
              else if strEq p "fast.peekI32" then ("i32", "sext")
              else if strEq p "fast.peekU8"  then ("i8",  "zext")
              else if strEq p "fast.peekU16" then ("i16", "zext")
              else ("i32", "zext")
            (lv, st3) = freshTmp st2
        emitLn fd (strConcat [lv, " = load ", lt, ", ptr ", ptr])
        storeInstr fd dst (strConcat [ext, " ", lt, " ", lv, " to i64"]) st3
    [a, v, _] | strEq p "fast.pokeI8" || strEq p "fast.pokeI16" || strEq p "fast.pokeI32" || strEq p "fast.pokeI64" ||
                strEq p "fast.pokeF32" || strEq p "fast.pokeF64" -> do
      (va, st1) <- loadScalar fd a st
      (vv, st2) <- loadScalar fd v st1
      let (ptr, st3) = freshTmp st2
      emitLn fd (strConcat [ptr, " = inttoptr i64 ", va, " to ptr"])
      st4 <-
        if strEq p "fast.pokeI64" then do
          emitLn fd (strConcat ["store i64 ", vv, ", ptr ", ptr])
          return st3
        else if strEq p "fast.pokeF32" then do
          emitLn fd (strConcat ["store float ", vv, ", ptr ", ptr])
          return st3
        else if strEq p "fast.pokeF64" then do
          emitLn fd (strConcat ["store double ", vv, ", ptr ", ptr])
          return st3
        else do
          let lt = if strEq p "fast.pokeI8" then "i8" else if strEq p "fast.pokeI16" then "i16" else "i32"
              (tv, stA) = freshTmp st3
          emitLn fd (strConcat [tv, " = trunc i64 ", vv, " to ", lt])
          emitLn fd (strConcat ["store ", lt, " ", tv, ", ptr ", ptr])
          return stA
      bindUnit fd dst st4
    [srcAddr, n, _] | strEq p "fast.copyPtrToStr" -> do
      (addr, st1) <- loadScalar fd srcAddr st
      (len, st2) <- loadScalar fd n st1
      emitLn fd (strConcat ["call void @fast_rt_copy_ptr_to_str(ptr ", varPtr dst, ", i64 ", addr, ", i64 ", len, ")"])
      return st2
    [dstAddr, s, _] | strEq p "fast.copyStrToPtr" -> do
      (addr, st1) <- loadScalar fd dstAddr st
      (ptr, len, st2) <- loadStrParts fd s st1
      let (src, st3) = freshTmp st2
      emitLn fd (strConcat [src, " = ptrtoint ptr ", ptr, " to i64"])
      emitUnitCall fd dst "@fast_rt_move_mem" (strConcat ["i64 ", addr, ", i64 ", src, ", i64 ", len]) st3
    [s, m, _] | strEq p "fast.openMode" -> do
      (sp, sl, st1) <- loadStrParts fd s st
      (vm, st2)     <- loadScalar fd m st1
      storeInstr fd dst (strConcat ["call i64 @fast_rt_open_mode(ptr ", sp, ", i64 ", sl, ", i64 ", vm, ")"]) st2
    [a, b, c, _] | strEq p "fast.hSeek" || strEq p "fast.hSetBuf" ||
                   strEq p "fast.copyMem" || strEq p "fast.moveMem" || strEq p "fast.fillMem" -> do
      (va, st1) <- loadScalar fd a st
      (vb, st2) <- loadScalar fd b st1
      (vc, st3) <- loadScalar fd c st2
      let args = strConcat ["i64 ", va, ", i64 ", vb, ", i64 ", vc]
      if strEq p "fast.hSeek" then storeInstr fd dst (strConcat ["call i64 @fast_rt_h_seek(", args, ")"]) st3
      else
        let fn = if strEq p "fast.hSetBuf" then "@fast_rt_h_set_buf"
                 else if strEq p "fast.copyMem" then "@fast_rt_copy_mem"
                 else if strEq p "fast.moveMem" then "@fast_rt_move_mem"
                 else "@fast_rt_fill_mem"
        in emitUnitCall fd dst fn args st3
    [k, h, l, m, f, _] | strEq p "fast.ioRaise" -> do
      (vk, st1)     <- loadScalar fd k st
      (vh, st2)     <- loadScalar fd h st1
      (lp, ll, st3) <- loadStrParts fd l st2
      (mp, ml, st4) <- loadStrParts fd m st3
      (fp, fl, st5) <- loadStrParts fd f st4
      emitUnitCall fd dst "@fast_rt_io_raise"
        (strConcat ["i64 ", vk, ", i64 ", vh, ", ptr ", lp, ", i64 ", ll, ", ptr ", mp, ", i64 ", ml, ", ptr ", fp, ", i64 ", fl]) st5
    [s, _] | strEq p "fast.openOut" || strEq p "fast.fileExists" || strEq p "fast.readFile" || strEq p "fast.fileView" || strEq p "fast.fileWindow" ||
             strEq p "fast.envHas" || strEq p "fast.envGet" || strEq p "fast.procArg" -> do
      (sp, sl, st1) <- loadStrParts fd s st
      let args = strConcat ["ptr ", sp, ", i64 ", sl]
      if strEq p "fast.openOut" then storeInstr fd dst (strConcat ["call i64 @fast_rt_open_out(", args, ")"]) st1
      else if strEq p "fast.fileExists" then emitBool8Call fd dst "@fast_rt_file_exists" args st1
      else if strEq p "fast.envHas" then emitBool8Call fd dst "@fast_rt_env_has" args st1
      else if strEq p "fast.procArg" then emitUnitCall fd dst "@fast_rt_proc_arg" args st1
      else do
        let fn = if strEq p "fast.fileWindow" then "@fast_rt_file_window"
                 else if strEq p "fast.fileView" then "@fast_rt_file_view"
                 else if strEq p "fast.readFile" then "@fast_rt_read_file" else "@fast_rt_env_get"
        emitLn fd (strConcat ["call void ", fn, "(ptr ", varPtr dst, ", ", args, ")"])
        return st1
    [fh, s, _] | strEq p "fast.putStr" -> do
      (vfd, st1)    <- loadScalar fd fh st
      (sp, sl, st2) <- loadStrParts fd s st1
      emitUnitCall fd dst "@fast_rt_put_str" (strConcat ["i64 ", vfd, ", ptr ", sp, ", i64 ", sl]) st2
    [fh, v, _] | strEq p "fast.putInt" || strEq p "fast.putChar" -> do
      (vfd, st1) <- loadScalar fd fh st
      (vv,  st2) <- loadScalar fd v st1
      let fn = if strEq p "fast.putInt" then "@fast_rt_put_int" else "@fast_rt_put_char"
      emitUnitCall fd dst fn (strConcat ["i64 ", vfd, ", i64 ", vv]) st2
    [valOp, _] | strEq p "fast.newRef" -> do
      let elemTy = operandMTy valOp
          Memory _ _ _ plans = esMemory st
          initialize ptr s = do
            st2 <- emitStoreAnyOp fd elemTy valOp ptr s
            bindVal fd dst ptr st2
      case smLookup (mvName dst) plans of
        Just (RefPlacement name) -> initialize (strAppend "%ref_" (sanitizeId name)) st
        Nothing -> do
          let (ptr, st1) = freshTmp st
          emitLn fd (strConcat [ptr, " = call ptr @fh_alloc(i64 ", llvmStride (llTy elemTy), ")"])
          initialize ptr st1
        _ -> die "internal error: invalid ref storage"
    [refOp, _] | strEq p "fast.readRef" -> do
      (rp, st1) <- loadScalar fd refOp st
      storeInstr fd dst (strConcat ["load ", llTy (mvTy dst), ", ptr ", rp, wideAlign (mvTy dst)]) st1
    [refOp, valOp, _] | strEq p "fast.writeRef" -> do
      (rp, st1) <- loadScalar fd refOp st
      st2 <- emitStoreAnyOp fd (operandMTy valOp) valOp rp st1
      bindUnit fd dst st2
    _ -> badPrim p

emitBinArith :: Int -> MVar -> Str -> Operand -> Operand -> EmitState -> IO EmitState
emitBinArith fd dst op a b st = do
  (va, st1) <- loadScalar fd a st
  (vb, st2) <- loadScalar fd b st1
  storeInstr fd dst (strConcat [op, " i64 ", va, ", ", vb]) st2

emitShift :: Int -> MVar -> Str -> Operand -> Operand -> EmitState -> IO EmitState
emitShift fd dst op a b st = do
  (va, st1) <- loadScalar fd a st
  (vb, st2) <- loadScalar fd b st1
  let (m, st3) = freshTmp st2
  emitLn fd (strConcat [m, " = and i64 ", vb, ", 63"])
  storeInstr fd dst (strConcat [op, " i64 ", va, ", ", m]) st3

emitCmp :: Int -> MVar -> Str -> Operand -> Operand -> EmitState -> IO EmitState
emitCmp fd dst predName a b st = do
  (va, st1) <- loadScalar fd a st
  (vb, st2) <- loadScalar fd b st1
  storeInstr fd dst (strConcat ["icmp ", predName, " i64 ", va, ", ", vb]) st2

emitUnsignedDivRem :: Int -> MVar -> Str -> Operand -> Operand -> EmitState -> IO EmitState
emitUnsignedDivRem fd dst op a (OInt k) st | k /= 0 = do
  (va, st1) <- loadScalar fd a st
  storeInstr fd dst (strConcat [op, " i64 ", va, ", ", showInt k]) st1
emitUnsignedDivRem fd dst op a b st = do
  let ty = llTy (mvTy dst)
  (va, st1) <- loadScalar fd a st
  (vb, st2) <- loadScalar fd b st1
  let (isZero, st3) = freshTmp st2
      (lDz,    st4) = freshLabel "udiv_dz" st3
      (lOk,    st5) = freshLabel "udiv_ok" st4
      (msgDz,  st6) = internMsg "divide by zero" st5
  emitLn fd (strConcat [isZero, " = icmp eq ", ty, " ", vb, ", 0"])
  emitLn fd (strConcat ["br i1 ", isZero, ", label %", lDz, ", label %", lOk])
  stB <- emitLbl fd lDz st6
  emitLn fd (strConcat ["call void @fast_rt_panic(ptr ", msgDz, ")"])
  emitLn fd "unreachable"
  stO <- emitLbl fd lOk stB
  storeInstr fd dst (strConcat [op, " ", ty, " ", va, ", ", vb]) stO

emitQuot :: Int -> MVar -> Operand -> Operand -> EmitState -> IO EmitState
emitQuot fd dst a (OInt k) st | k /= 0 && k /= -1 = do
  (va, st1) <- loadScalar fd a st
  storeInstr fd dst (strConcat ["sdiv i64 ", va, ", ", showInt k]) st1
emitQuot fd dst a b st = do
  let ty = llTy (mvTy dst)
  (va, st1) <- loadScalar fd a st
  (vb, st2) <- loadScalar fd b st1
  let (isZero, st3)  = freshTmp st2
      (lDz,    st4)  = freshLabel "quot_dz" st3
      (lChk,   st5)  = freshLabel "quot_chk" st4
      (lOvf,   st6)  = freshLabel "quot_ovf" st5
      (lOk,    st7)  = freshLabel "quot_ok" st6
      (msgDz,  st8)  = internMsg "divide by zero" st7
      (msgOvf, st9)  = internMsg "arithmetic overflow" st8
      (isMin,  st10) = freshTmp st9
      (isNeg1, st11) = freshTmp st10
      (isOvf,  st12) = freshTmp st11
  emitLn fd (strConcat [isZero, " = icmp eq ", ty, " ", vb, ", 0"])
  emitLn fd (strConcat ["br i1 ", isZero, ", label %", lDz, ", label %", lChk])
  stB <- emitLbl fd lDz st12
  emitLn fd (strConcat ["call void @fast_rt_panic(ptr ", msgDz, ")"])
  emitLn fd "unreachable"
  stC <- emitLbl fd lChk stB
  emitLn fd (strConcat [isMin, " = icmp eq ", ty, " ", va, ", ", if strEq ty "i64" then "-9223372036854775808" else "-170141183460469231731687303715884105728"])
  emitLn fd (strConcat [isNeg1, " = icmp eq ", ty, " ", vb, ", -1"])
  emitLn fd (strConcat [isOvf, " = and i1 ", isMin, ", ", isNeg1])
  emitLn fd (strConcat ["br i1 ", isOvf, ", label %", lOvf, ", label %", lOk])
  stV <- emitLbl fd lOvf stC
  emitLn fd (strConcat ["call void @fast_rt_panic(ptr ", msgOvf, ")"])
  emitLn fd "unreachable"
  stO <- emitLbl fd lOk stV
  storeInstr fd dst (strConcat ["sdiv ", ty, " ", va, ", ", vb]) stO

emitRem :: Int -> MVar -> Operand -> Operand -> EmitState -> IO EmitState
emitRem fd dst a (OInt k) st | k /= 0 && k /= -1 = do
  (va, st1) <- loadScalar fd a st
  storeInstr fd dst (strConcat ["srem i64 ", va, ", ", showInt k]) st1
emitRem fd dst a b st = do
  let ty = llTy (mvTy dst)
  (va, st1) <- loadScalar fd a st
  (vb, st2) <- loadScalar fd b st1
  let (isZero, st3) = freshTmp st2
      (lDz,    st4) = freshLabel "rem_dz" st3
      (lChk,   st5) = freshLabel "rem_chk" st4
      (lDo,    st6) = freshLabel "rem_do" st5
      (lDone,  st7) = freshLabel "rem_done" st6
      (msgDz,  st8) = internMsg "divide by zero" st7
      (isNeg1, st9) = freshTmp st8
      (r,     st10) = freshTmp st9
  emitLn fd (strConcat [isZero, " = icmp eq ", ty, " ", vb, ", 0"])
  emitLn fd (strConcat ["br i1 ", isZero, ", label %", lDz, ", label %", lChk])
  stB <- emitLbl fd lDz st10
  emitLn fd (strConcat ["call void @fast_rt_panic(ptr ", msgDz, ")"])
  emitLn fd "unreachable"
  stC <- emitLbl fd lChk stB
  emitLn fd (strConcat [isNeg1, " = icmp eq ", ty, " ", vb, ", -1"])
  emitLn fd (strConcat ["br i1 ", isNeg1, ", label %", lDone, ", label %", lDo])
  stDo <- emitLbl fd lDo stC
  emitLn fd (strConcat [r, " = srem ", ty, " ", va, ", ", vb])
  emitLn fd (strAppend "br label %" lDone)
  stDn <- emitLbl fd lDone stDo
  storeInstr fd dst (strConcat ["phi ", ty, " [ 0, %", lChk, " ], [ ", r, ", %", lDo, " ]"]) stDn

emitWide :: Int -> MVar -> Str -> [Operand] -> EmitState -> IO EmitState
emitWide fd dst op [a] st = do
  (x, st1) <- loadScalar fd a st
  if elemStr op ["sext", "zext"] then
    storeInstr fd dst (strConcat [op, " i64 ", x, " to i128"]) st1
  else if strEq op "hi" then do
    let (h, st2) = freshTmp st1
    emitLn fd (strConcat [h, " = lshr i128 ", x, ", 64"])
    storeInstr fd dst (strConcat ["trunc i128 ", h, " to i64"]) st2
  else storeInstr fd dst (strConcat ["trunc i128 ", x, " to i64"]) st1
emitWide fd dst op [a,b] st
  | strEq op "sdiv" = emitQuot fd dst a b st
  | strEq op "srem" = emitRem fd dst a b st
  | elemStr op ["udiv", "urem"] = emitUnsignedDivRem fd dst op a b st
  | otherwise = do
      (x, st1) <- loadScalar fd a st
      (y, st2) <- loadScalar fd b st1
      if strEq op "pack" then do
        let (h, st3) = freshTmp st2
            (l, st4) = freshTmp st3
            (v, st5) = freshTmp st4
        emitLn fd (strConcat [h, " = zext i64 ", x, " to i128"])
        emitLn fd (strConcat [l, " = zext i64 ", y, " to i128"])
        emitLn fd (strConcat [v, " = shl i128 ", h, ", 64"])
        storeInstr fd dst (strConcat ["or i128 ", v, ", ", l]) st5
      else if elemStr op ["shl", "lshr", "ashr"] then do
        let (count, st3) = freshTmp st2
            (masked, st4) = freshTmp st3
        emitLn fd (strConcat [count, " = zext i64 ", y, " to i128"])
        emitLn fd (strConcat [masked, " = and i128 ", count, ", 127"])
        storeInstr fd dst (strConcat [op, " i128 ", x, ", ", masked]) st4
      else do
        let cmp = if mtyEq (mvTy dst) MBool then "icmp " else ""
        storeInstr fd dst (strConcat [cmp, op, " i128 ", x, ", ", y]) st2
emitWide _ _ op _ _ = badPrim op

-- The length word is immutable after initialization. Only the payload
-- participates in the atomic modification order. Reject negative indices
-- with the same unsigned comparison that protects the end of the array.
emitAtomicAt :: Int -> IO ()
emitAtomicAt fd =
  mapM_ (hPutStrLn fd)
    [ "@.atomic_bounds = private constant [21 x i8] c\"invalid atomic index\\00\""
    , "define internal ptr @fh_atomic_at(ptr %a, i64 %i) alwaysinline {"
    , "entry:"
    , "  %null = icmp eq ptr %a, null"
    , "  br i1 %null, label %bad, label %bounds"
    , "bounds:"
    , "  %n = load i64, ptr %a, align 8"
    , "  %ok = icmp ult i64 %i, %n"
    , "  br i1 %ok, label %access, label %bad"
    , "access:"
    , "  %offset = add i64 %i, 1"
    , "  %p = getelementptr inbounds i64, ptr %a, i64 %offset"
    , "  ret ptr %p"
    , "bad:"
    , "  call void @fast_rt_panic(ptr @.atomic_bounds)"
    , "  unreachable"
    , "}"
    ]

emitAtomic :: Int -> MVar -> Str -> [Operand] -> EmitState -> IO EmitState
emitAtomic fd dst op [n,v,_] st | strEq op "new" = do
  (len, st1) <- loadScalar fd n st
  (val, st2) <- loadScalar fd v st1
  storeInstr fd dst (strConcat ["call ptr @fast_rt_atomic_new(i64 ", len, ", i64 ", val, ")"]) st2
emitAtomic fd dst op (a:i:args) st = do
  (base, st1) <- loadScalar fd a st
  (idx, st2) <- loadScalar fd i st1
  let (ptr, st3) = freshTmp st2
  emitLn fd (strConcat [ptr, " = call ptr @fh_atomic_at(ptr ", base, ", i64 ", idx, ")"])
  case args of
    [_] ->
      let order = if strEq op "acquire" then "acquire" else "monotonic"
      in storeInstr fd dst (strConcat ["load atomic i64, ptr ", ptr, " ", order, ", align 8"]) st3
    [x,_] -> do
      (v, st4) <- loadScalar fd x st3
      if elemStr op ["add","exchange"] then
        let instr = if strEq op "add" then "add" else "xchg"
        in storeInstr fd dst (strConcat ["atomicrmw ", instr, " ptr ", ptr, ", i64 ", v, " acq_rel, align 8"]) st4
      else do
        let order = if strEq op "release" then "release" else "monotonic"
        emitLn fd (strConcat ["store atomic i64 ", v, ", ptr ", ptr, " ", order, ", align 8"])
        bindUnit fd dst st4
    [x,y,_] -> do
      (v, st4) <- loadScalar fd x st3
      (w, st5) <- loadScalar fd y st4
      let (pair, st6) = freshTmp st5
      emitLn fd (strConcat [pair, " = cmpxchg ptr ", ptr, ", i64 ", v, ", i64 ", w, " acq_rel acquire, align 8"])
      storeInstr fd dst (strConcat ["extractvalue { i64, i1 } ", pair, ", 0"]) st6
    _ -> badPrim op
emitAtomic _ _ op _ _ = badPrim op
