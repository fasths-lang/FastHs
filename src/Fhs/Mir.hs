module Fhs.Mir where
import Fhs.Util
import Fhs.StrMap
import Fhs.Types
import Fhs.Spec

-- =========================================================================
-- MIR Data Structures (with explicit storage classes)
-- =========================================================================

data Storage
  = SReg
  | SSlot
  | SParamVal
  | SParamRef

storageEq :: Storage -> Storage -> Bool
storageEq SReg      SReg      = True
storageEq SSlot     SSlot     = True
storageEq SParamVal SParamVal = True
storageEq SParamRef SParamRef = True
storageEq _         _         = False

-- MVar name ty storage
data MVar = MVar Str MTy Storage

mvName :: MVar -> Str
mvName (MVar n _ _) = n

mvTy :: MVar -> MTy
mvTy (MVar _ t _) = t

mvSt :: MVar -> Storage
mvSt (MVar _ _ s) = s

mvarEq :: MVar -> MVar -> Bool
mvarEq (MVar n1 t1 s1) (MVar n2 t2 s2) =
  strEq n1 n2 && mtyEq t1 t2 && storageEq s1 s2

data Operand
  = OVar MVar
  | OInt Int
  | OFloat FPWidth Int
  | OBool Bool
  | OUnit
  | OStr Str
  | OStrList MTy Str

data MRhs
  = RAtom Operand
  | RPrim Str [Operand]
  | RCall Str [Operand]
  | RParallel ParMode Str Operand Operand [Operand]
  | RCon Int Int [Operand]
  | RAlloc Int Int [Operand]
  | RConstCell Int Int
  | RField Operand Int Int
  | RTag Operand

data MStmt
  = SSet MVar MRhs
  | SIf Operand [MStmt] [MStmt]
  | SSwitch Operand [(Int, [MStmt])] [MStmt]
  | SLoop [MStmt]
  | SContinue
  | SRegion Operand MVar [MStmt]
  | SReturn Operand
  | STrap Str
  | SPanic Operand
  | SExit Operand

-- MFun name params retTy inRegion body
data MFun = MFun Str [MVar] MTy Bool [MStmt]

mfName :: MFun -> Str
mfName (MFun n _ _ _ _) = n

mfParams :: MFun -> [MVar]
mfParams (MFun _ ps _ _ _) = ps

mfRet :: MFun -> MTy
mfRet (MFun _ _ r _ _) = r

mfInRegion :: MFun -> Bool
mfInRegion (MFun _ _ _ ir _) = ir

mfBody :: MFun -> [MStmt]
mfBody (MFun _ _ _ _ b) = b

-- MProg layouts funs mainName exports
data MProg = MProg [Layout] [MFun] Str [FExport]

mpLayouts :: MProg -> [Layout]
mpLayouts (MProg ls _ _ _) = ls

mpFuns :: MProg -> [MFun]
mpFuns (MProg _ fs _ _) = fs

mpMain :: MProg -> Str
mpMain (MProg _ _ m _) = m

mpExports :: MProg -> [FExport]
mpExports (MProg _ _ _ es) = es

operandMTy :: Operand -> MTy
operandMTy (OVar v)  = mvTy v
operandMTy (OInt _)  = MInt
operandMTy (OFloat w _) = MFloat w
operandMTy (OBool _) = MBool
operandMTy OUnit     = MUnit
operandMTy (OStr _)       = MStr
operandMTy (OStrList t _) = t

rhsOperands :: MRhs -> [Operand]
rhsOperands (RAtom op)        = [op]
rhsOperands (RPrim _ ops)     = ops
rhsOperands (RCall _ ops)     = ops
rhsOperands (RParallel _ _ w n ops) = w : n : ops
rhsOperands (RCon _ _ ops)    = ops
rhsOperands (RAlloc _ _ ops)  = ops
rhsOperands (RConstCell _ _)  = []
rhsOperands (RField op _ _)   = [op]
rhsOperands (RTag op)         = [op]

-- Each site has its own lifted worker, even in branches and tail loops.
parallelSites :: [MFun] -> [(ParMode, Str)]
parallelSites funs =
  let sites ss = concatMap site ss
      site (SSet _ (RParallel mode fn _ _ _)) = [(mode, fn)]
      site (SIf _ t e) = sites t ++ sites e
      site (SSwitch _ as d) = concatMap (\(_, bs) -> sites bs) as ++ sites d
      site (SLoop bs) = sites bs
      site (SRegion _ _ bs) = sites bs
      site _ = []
  in concatMap (\fn -> sites (mfBody fn)) funs

isLocalStorage :: Storage -> Bool
isLocalStorage SReg  = True
isLocalStorage SSlot = True
isLocalStorage _     = False

collectLocals :: [MStmt] -> [MVar]
collectLocals ss0 =
  let addVar v (seen, acc) =
        if isLocalStorage (mvSt v) && not (smMember (mvName v) seen)
        then (smInsert (mvName v) () seen, v : acc)
        else (seen, acc)
      goStmts []     st = st
      goStmts (s:ss) st = goStmts ss (go s st)
      go (SSet v _)         st = addVar v st
      go (SIf _ t e)        st = goStmts e (goStmts t st)
      go (SSwitch _ as d)   st = goStmts d (foldl (\s (_, bs) -> goStmts bs s) st as)
      go (SLoop ss)         st = goStmts ss st
      go SContinue          st = st
      go (SRegion _ dst ss) st = goStmts ss (addVar dst st)
      go (SReturn _)        st = st
      go (STrap _)          st = st
      go (SPanic _)         st = st
      go (SExit _)          st = st
      (_, revVars) = goStmts ss0 (smEmpty, [])
  in reverse revVars

funFrameBytes :: [Layout] -> MFun -> Int
funFrameBytes layouts fn =
  sum (map (\v -> mtySize layouts (mvTy v)) (collectLocals (mfBody fn)))

-- =========================================================================
-- Lowering from First-Order IR (FProg) to MIR (MProg)
-- =========================================================================

data Dest = DVar MVar | DRet
data LoopMode
  = LNone
  | LTail Str [MVar]
  | LCons Str [MVar] MVar Int

lowerProgram :: FProg -> MProg
lowerProgram (FProg layouts funs mainFn exps) =
  MProg layouts (map lowerFun funs) mainFn exps

hasTailSelfCall :: Str -> FExp -> Bool
hasTailSelfCall self e =
  case e of
    FCall fn _      -> strEq fn self
    FLet _ _ b      -> hasTailSelfCall self b
    FIf _ t f       -> hasTailSelfCall self t || hasTailSelfCall self f
    FCase _ alts md ->
      any (\(_, _, b) -> hasTailSelfCall self b) alts ||
      case md of { Just d -> hasTailSelfCall self d; Nothing -> False }
    _ -> False

mentionsCall :: Str -> FExp -> Bool
mentionsCall self e =
  case e of
    FCall fn _      -> strEq fn self
    FLet _ rhs b    -> mentionsCall self rhs || mentionsCall self b
    FIf _ t f       -> mentionsCall self t || mentionsCall self f
    FCase _ alts md ->
      any (\(_, _, b) -> mentionsCall self b) alts ||
      case md of { Just d -> mentionsCall self d; Nothing -> False }
    FRegion _ b     -> mentionsCall self b
    _               -> False

atomIsVar :: Str -> Atom -> Bool
atomIsVar nm (AVar (x, _)) = strEq nm x
atomIsVar _  _             = False

checkConsLoop :: Str -> Int -> FExp -> (Bool, Bool)
checkConsLoop self layIdx e =
  case e of
    FLet (vn, _) (FCall fn _) (FAlloc (MList i) _ [h, AVar (t, _)])
      | strEq fn self && i == layIdx && strEq vn t && not (atomIsVar vn h) ->
        (True, True)
    FLet _ rhs b ->
      if mentionsCall self rhs then (False, False)
      else checkConsLoop self layIdx b
    FIf _ t f ->
      let (ht, st) = checkConsLoop self layIdx t
          (hf, sf) = checkConsLoop self layIdx f
      in (ht || hf, st && sf)
    FCase _ alts md ->
      let step (hAcc, sAcc) (_, _, b) =
            let (hb, sb) = checkConsLoop self layIdx b
            in (hAcc || hb, sAcc && sb)
          (ha, sa) = foldl step (False, True) alts
      in case md of
           Just d  -> let (hd, sd) = checkConsLoop self layIdx d in (ha || hd, sa && sd)
           Nothing -> (ha, sa)
    FRegion _ _ -> (False, False)
    _ -> (False, not (mentionsCall self e))

lowerFun :: FFun -> MFun
lowerFun (FFun name fparams ret inReg fbody) =
  let params = map (\(n, t) -> MVar n t (if isScalarMTy t then SParamVal else SParamRef)) fparams
      allScalar = all (\p -> isScalarMTy (mvTy p)) params
      -- SSlot temporaries snapshot all incoming aggregates before any loop
      -- variable changes. The frame check accounts for both sets of slots.
      canTail = hasTailSelfCall name fbody
      consLay =
        if not canTail && allScalar && inReg then
          case ret of
            MList i ->
              let (hasC, safeC) = checkConsLoop name i fbody
              in if hasC && safeC then Just i else Nothing
            _ -> Nothing
        else Nothing
      body =
        if canTail then
          let loopVars  = map (\p -> MVar (strAppend "lp_" (mvName p)) (mvTy p) (localStorage (mvTy p))) params
              initStmts = map (\(lv, p) -> SSet lv (RAtom (OVar p))) (zip loopVars params)
              vmap0     = smFromList (map (\(p, lv) -> (mvName p, lv)) (zip params loopVars))
              (loopBody, _) = lowerExp (LTail name loopVars) ret vmap0 DRet fbody 0
          in initStmts ++ [SLoop loopBody]
        else case consLay of
          Just layIdx ->
            let loopVars  = map (\p -> MVar (strAppend "lp_" (mvName p)) (mvTy p) SReg) params
                accVar    = MVar "trmc_acc" (MList layIdx) SReg
                initStmts = SSet accVar (RConstCell layIdx 0)
                          : map (\(lv, p) -> SSet lv (RAtom (OVar p))) (zip loopVars params)
                vmap0     = smFromList (map (\(p, lv) -> (mvName p, lv)) (zip params loopVars))
                (loopBody, _) = lowerExp (LCons name loopVars accVar layIdx) ret vmap0 DRet fbody 0
            in initStmts ++ [SLoop loopBody]
          Nothing ->
            let vmap0 = smFromList (map (\p -> (mvName p, p)) params)
                (ss, _) = lowerExp LNone ret vmap0 DRet fbody 0
            in ss
  in MFun name params ret inReg body

freshMVar :: Str -> MTy -> Storage -> Int -> (MVar, Int)
freshMVar pfx ty st n = (MVar (strConcat [pfx, "_", showInt n]) ty st, n + 1)

localStorage :: MTy -> Storage
localStorage t = if isScalarMTy t then SReg else SSlot

lookupMVar :: StrMap MVar -> Str -> MVar
lookupMVar vmap n =
  case smLookup n vmap of
    Just v  -> v
    Nothing -> die (strAppend "internal error: unbound variable in MIR lowering: " n)

lowerAtom :: StrMap MVar -> Atom -> Operand
lowerAtom vmap (AVar (n, _)) = OVar (lookupMVar vmap n)
lowerAtom _    (AInt k)      = OInt k
lowerAtom _    (AFloat w k)  = OFloat w k
lowerAtom _    (ABool b)     = OBool b
lowerAtom _    AUnit         = OUnit
lowerAtom _    (AStr s)       = OStr s
lowerAtom _    (AStrList t s) = OStrList t s

stmtsTerminate :: [MStmt] -> Bool
stmtsTerminate []     = False
stmtsTerminate [s]    = stmtTerminates s
stmtsTerminate (_:ss) = stmtsTerminate ss

stmtTerminates :: MStmt -> Bool
stmtTerminates (SReturn _)      = True
stmtTerminates (STrap _)        = True
stmtTerminates (SPanic _)       = True
stmtTerminates (SExit _)        = True
stmtTerminates SContinue        = True
stmtTerminates (SLoop _)        = True
stmtTerminates (SRegion _ _ ss) = stmtsTerminate ss
stmtTerminates (SIf _ t e)      = stmtsTerminate t && stmtsTerminate e
stmtTerminates (SSwitch _ as d) = all (\(_, ss) -> stmtsTerminate ss) as && stmtsTerminate d
stmtTerminates (SSet _ _)       = False

emitRhs :: MTy -> Dest -> MRhs -> Int -> ([MStmt], Int)
emitRhs _     (DVar v) rhs cnt = ([SSet v rhs], cnt)
emitRhs retTy DRet     rhs cnt =
  let (tmp, cnt1) = freshMVar "ret" retTy (localStorage retTy) cnt
  in ([SSet tmp rhs, SReturn (OVar tmp)], cnt1)

emitTailContinue :: [MVar] -> [Operand] -> Int -> ([MStmt], Int)
emitTailContinue loopVars ops cnt =
  let mkTmps []     c acc = (reverse acc, c)
      mkTmps (lv:r) c acc =
        let (t, c1) = freshMVar "tco" (mvTy lv) (localStorage (mvTy lv)) c
        in mkTmps r c1 (t : acc)
      (tmps, cnt1) = mkTmps loopVars cnt []
      evalTmps   = map (\(t, op) -> SSet t (RAtom op)) (zip tmps ops)
      updateVars = map (\(lv, t) -> SSet lv (RAtom (OVar t))) (zip loopVars tmps)
  in (evalTmps ++ updateVars ++ [SContinue], cnt1)

emitConsBase :: MTy -> MVar -> FExp -> StrMap MVar -> Int -> ([MStmt], Int)
emitConsBase retTy acc fexp vmap cnt =
  case fexp of
    FConstCell (MList _) 0 -> ([SReturn (OVar acc)], cnt)
    FAtom a ->
      let (outV, cnt1) = freshMVar "trmc_out" retTy SReg cnt
      in ([SSet outV (RPrim "fast.listAppend" [OVar acc, lowerAtom vmap a]), SReturn (OVar outV)], cnt1)
    _ ->
      let (baseV, cnt1) = freshMVar "trmc_base" retTy SReg cnt
          (bs, cnt2)    = lowerExp LNone retTy vmap (DVar baseV) fexp cnt1
          (outV, cnt3)  = freshMVar "trmc_out" retTy SReg cnt2
      in if stmtsTerminate bs then (bs, cnt2)
         else (bs ++ [SSet outV (RPrim "fast.listAppend" [OVar acc, OVar baseV]), SReturn (OVar outV)], cnt3)

lowerExp :: LoopMode -> MTy -> StrMap MVar -> Dest -> FExp -> Int -> ([MStmt], Int)
lowerExp loopMode retTy vmap dest fexp cnt =
  case (dest, loopMode, fexp) of
    (DRet, LCons selfName loopVars acc layIdx, FLet (vn, _) (FCall fn args) (FAlloc (MList i) _ [h, AVar (t, _)]))
      | strEq fn selfName && i == layIdx && strEq vn t && not (atomIsVar vn h) ->
        let snocStmt = SSet acc (RPrim "fast.listSnoc" [OInt 8, OVar acc, lowerAtom vmap h])
            (contStmts, cnt1) = emitTailContinue loopVars (map (lowerAtom vmap) args) cnt
        in (snocStmt : contStmts, cnt1)
    (DRet, LCons _ _ acc _, FAtom _)         -> emitConsBase retTy acc fexp vmap cnt
    (DRet, LCons _ _ acc _, FCall _ _)       -> emitConsBase retTy acc fexp vmap cnt
    (DRet, LCons _ _ acc _, FPrim _ _)       -> emitConsBase retTy acc fexp vmap cnt
    (DRet, LCons _ _ acc _, FParallel _ _ _ _ _) -> emitConsBase retTy acc fexp vmap cnt
    (DRet, LCons _ _ acc _, FAlloc _ _ _)    -> emitConsBase retTy acc fexp vmap cnt
    (DRet, LCons _ _ acc _, FConstCell _ _)  -> emitConsBase retTy acc fexp vmap cnt
    _ ->
      case fexp of
        FAtom a ->
          let op = lowerAtom vmap a
          in case dest of
               DVar v -> ([SSet v (RAtom op)], cnt)
               DRet   -> ([SReturn op], cnt)
        FCall fn args ->
          case (dest, loopMode) of
            (DRet, LTail selfName loopVars) ->
              if strEq fn selfName then
                emitTailContinue loopVars (map (lowerAtom vmap) args) cnt
              else emitRhs retTy dest (RCall fn (map (lowerAtom vmap) args)) cnt
            _ -> emitRhs retTy dest (RCall fn (map (lowerAtom vmap) args)) cnt
        FParallel m fn w n args ->
          emitRhs retTy dest (RParallel m fn (lowerAtom vmap w) (lowerAtom vmap n) (map (lowerAtom vmap) args)) cnt
        FPrim p args ->
          emitRhs retTy dest (RPrim p (map (lowerAtom vmap) args)) cnt
        FCon (MData layIdx) tag args ->
          emitRhs retTy dest (RCon layIdx tag (map (lowerAtom vmap) args)) cnt
        FCon t _ _ ->
          die (strAppend "internal error: FCon with non-data type " (showMTy t))
        FAlloc ty tag args ->
          emitRhs retTy dest (RAlloc (boxedLayoutIndex ty) tag (map (lowerAtom vmap) args)) cnt
        FConstCell ty tag ->
          emitRhs retTy dest (RConstCell (boxedLayoutIndex ty) tag) cnt
        FRegion cap body ->
          let opCap = lowerAtom vmap cap
          in case dest of
               DVar v ->
                 let (bs, cnt1) = lowerExp LNone retTy vmap (DVar v) body cnt
                 in ([SRegion opCap v bs], cnt1)
               DRet ->
                 let (tmp, cnt1) = freshMVar "reg_ret" retTy (localStorage retTy) cnt
                     (bs,  cnt2) = lowerExp LNone retTy vmap (DVar tmp) body cnt1
                 in if stmtsTerminate bs
                    then ([SRegion opCap tmp bs], cnt2)
                    else ([SRegion opCap tmp bs, SReturn (OVar tmp)], cnt2)
        FLet (vn, vt) rhs body ->
          let mv = MVar vn vt (localStorage vt)
              (s1, cnt1) = lowerExp LNone retTy vmap (DVar mv) rhs cnt
          in if stmtsTerminate s1
             then (s1, cnt1)
             else
               let (s2, cnt2) = lowerExp loopMode retTy (smInsert vn mv vmap) dest body cnt1
               in (s1 ++ s2, cnt2)
        FIf c t e ->
          let (st, cnt1) = lowerExp loopMode retTy vmap dest t cnt
              (se, cnt2) = lowerExp loopMode retTy vmap dest e cnt1
          in ([SIf (lowerAtom vmap c) st se], cnt2)
        FCase a alts mdef ->
          let opA = lowerAtom vmap a
              (tagVar, cnt1) = freshMVar "tag" MInt SReg cnt
              lowerAlts []     c acc = (reverse acc, c)
              lowerAlts (al:r) c acc =
                let (al', c1) = lowerAlt loopMode retTy vmap dest opA al c
                in lowerAlts r c1 (al' : acc)
              (alts', cnt2) = lowerAlts alts cnt1 []
              (defStmts, cnt3) =
                case mdef of
                  Just d  -> lowerExp loopMode retTy vmap dest d cnt2
                  Nothing -> ([STrap "impossible constructor tag"], cnt2)
          in ([SSet tagVar (RTag opA), SSwitch (OVar tagVar) alts' defStmts], cnt3)
        FTrap msg -> ([STrap msg], cnt)
        FPanic a  -> ([SPanic (lowerAtom vmap a)], cnt)
        FExit a   -> ([SExit (lowerAtom vmap a)], cnt)

lowerAlt :: LoopMode -> MTy -> StrMap MVar -> Dest -> Operand -> (Int, [FVar], FExp) -> Int -> ((Int, [MStmt]), Int)
lowerAlt loopMode retTy vmap dest opA (tag, fvars, body) cnt =
  let mvs      = map (\(fn, ft) -> MVar fn ft (localStorage ft)) fvars
      extracts = map (\(idx, mv) -> SSet mv (RField opA tag idx)) (zipIdx mvs)
      vmap'    = foldl (\m mv -> smInsert (mvName mv) mv m) vmap mvs
      (bodyStmts, cnt1) = lowerExp loopMode retTy vmap' dest body cnt
  in ((tag, extracts ++ bodyStmts), cnt1)

-- =========================================================================
-- Pretty Printer for --dump-mir
-- =========================================================================

showStorage :: Storage -> Str
showStorage SReg      = "reg"
showStorage SSlot     = "slot"
showStorage SParamVal = "param_val"
showStorage SParamRef = "param_ref"

showMVar :: MVar -> Str
showMVar v = strConcat [mvName v, ":", showMTy (mvTy v), "@", showStorage (mvSt v)]

-- MIR dumps are line oriented. Quote bytes, including non-ASCII bytes,
-- so an embedded newline or quote cannot turn into another instruction.
mirLiteral :: Str -> Str
mirLiteral s =
  let digit d = chr (if d < 10 then ord '0' + d else ord 'a' + d - 10)
      go i acc =
        if i < 0 then strFromChars ('"' : acc)
        else let ch = strAt s i
                 b = ord ch
             in if b >= 32 && b <= 126 && b /= 34 && b /= 92
                then go (i - 1) (ch : acc)
                else go (i - 1) ('\\' : 'x' : digit (quot b 16) : digit (rem b 16) : acc)
  in go (strLen s - 1) ['"']

showParallelMode :: ParMode -> Str
showParallelMode ParRange = "range"
showParallelMode ParChannel = "channel"
showParallelMode ParMap = "map"
showParallelMode ParMapSum = "mapSum"
showParallelMode ParRangeSum = "rangeSum"
showParallelMode ParWindowSum = "windowSum"

showOperand :: Operand -> Str
showOperand (OVar v)  = mvName v
showOperand (OInt k)  = showInt k
showOperand (OFloat w k) = showAtom (AFloat w k)
showOperand (OBool b) = if b then "true" else "false"
showOperand OUnit     = "()"
showOperand (OStr s)       = mirLiteral s
showOperand (OStrList t s) = strConcat [mirLiteral s, ":", showMTy t]

showMRhs :: MRhs -> Str
showMRhs (RAtom op)        = showOperand op
showMRhs (RPrim p ops)     = strConcat ["prim[", p, "](", strJoin ", " (map showOperand ops), ")"]
showMRhs (RParallel mode f w n ops) = strConcat ["parallel[", showParallelMode mode, "] ", f, "(", strJoin ", " (map showOperand (w : n : ops)), ")"]
showMRhs (RCall f ops)     = strConcat ["call ", f, "(", strJoin ", " (map showOperand ops), ")"]
showMRhs (RCon l tag ops)  = strConcat ["con L", showInt l, "#", showInt tag, "(", strJoin ", " (map showOperand ops), ")"]
showMRhs (RAlloc l tag ops)= strConcat ["alloc L", showInt l, "#", showInt tag, "(", strJoin ", " (map showOperand ops), ")"]
showMRhs (RConstCell l t)  = strConcat ["const_cell L", showInt l, "#", showInt t]
showMRhs (RField op t idx) = strConcat ["field(", showOperand op, ", tag=", showInt t, ", idx=", showInt idx, ")"]
showMRhs (RTag op)         = strConcat ["tag(", showOperand op, ")"]

showMStmts :: Int -> [MStmt] -> Str
showMStmts ind ss = strConcat (map (showMStmt ind) ss)

showMStmt :: Int -> MStmt -> Str
showMStmt ind stmt =
  let pad = indentStr ind
  in case stmt of
       SSet v rhs -> strConcat [pad, showMVar v, " = ", showMRhs rhs, "\n"]
       SIf c t e ->
         strConcat [pad, "if ", showOperand c, " {\n", showMStmts (ind + 2) t, pad, "} else {\n", showMStmts (ind + 2) e, pad, "}\n"]
       SSwitch s alts def ->
         strConcat
           [ pad, "switch ", showOperand s, " {\n"
           , strConcat (map (\(tag, ss) -> strConcat [indentStr (ind + 2), "case ", showInt tag, ":\n", showMStmts (ind + 4) ss]) alts)
           , indentStr (ind + 2), "default:\n", showMStmts (ind + 4) def
           , pad, "}\n"
           ]
       SLoop ss -> strConcat [pad, "loop {\n", showMStmts (ind + 2) ss, pad, "}\n"]
       SContinue -> strAppend pad "continue\n"
       SRegion cap dst ss ->
         strConcat [pad, showMVar dst, " = region(", showOperand cap, ") {\n", showMStmts (ind + 2) ss, pad, "}\n"]
       SReturn op -> strConcat [pad, "return ", showOperand op, "\n"]
       STrap msg  -> strConcat [pad, "trap ", mirLiteral msg, "\n"]
       SPanic op  -> strConcat [pad, "panic ", showOperand op, "\n"]
       SExit op   -> strConcat [pad, "exit ", showOperand op, "\n"]

showMProg :: MProg -> Str
showMProg (MProg layouts funs mainFn _) =
  strConcat
    [ "=== MIR Layouts ===\n"
    , strConcat (map (\(i, Layout nm cons boxed) ->
                        strConcat [ "L", showInt i, if boxed then " [boxed] " else " [val] "
                                  , "(", nm, ", ", showInt (layoutSize layouts i), " bytes) = "
                                  , strJoin " | " (map (\(c, fs) -> strConcat [c, "(", strJoin ", " (map showMTy fs), ")"]) cons)
                                  , "\n"
                                  ]) (zipIdx layouts))
    , "\n=== MIR Entry: ", mainFn, " ===\n\n"
    , strConcat (map (showMFun layouts) funs)
    ]

showMFun :: [Layout] -> MFun -> Str
showMFun layouts fn@(MFun name params ret inReg body) =
  strConcat
    [ "fn ", name, if inReg then " [region]" else ""
    , "(", strJoin ", " (map showMVar params)
    , ") -> ", showMTy ret
    , "  [frame=", showInt (funFrameBytes layouts fn), " bytes] {\n"
    , showMStmts 2 body
    , "}\n\n"
    ]
