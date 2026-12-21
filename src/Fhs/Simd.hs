module Fhs.Simd where
import Fhs.Util
import Fhs.StrMap
import Fhs.Types
import Fhs.Mir

-- A successful plan certifies every instruction, including unused results,
-- to be straight-line, total lane-wise arithmetic. Only Ints can be reduced.
-- Degree 5 denotes unknown or >4, including all bitwise operations.
data VectorPlan = ScalarOnly | PackedPlan [Str] Str Int

laneType :: Str -> Int -> Str
laneType et width = strConcat ["<", showInt width, " x ", et, ">"]

laneValues :: [Int] -> Str
laneValues ns = strConcat ["<", strJoin ", " (map (\n -> strAppend "i64 " (showInt n)) ns), ">"]

splat :: Str -> Int -> Str -> Str -> [Str]
splat et width name val =
  let t = laneType et width
  in [strConcat [name, ".one = insertelement ", t, " poison, ", et, " ", val, ", i32 0"],
      strConcat [name, " = shufflevector ", t, " ", name, ".one, ", t, " poison, <",
                 showInt width, " x i32> zeroinitializer"]]

-- A lifted named callback may consist solely of a tail call permuting
-- captures and index. Reorder the callee's *formal parameters* for the
-- analysis only. Require a bijection before using its lane expressions.
-- Scalar fallback and sampling always call the original worker.
arithmeticBody :: StrMap MFun -> MFun -> MFun
arithmeticBody functions root =
  let visit 0 fn = fn
      visit fuel fn =
        case mfBody fn of
          [SSet result (RCall name args), SReturn (OVar out)] | mvarEq result out ->
            case smLookup name functions of
              Just callee | not (mfInRegion callee) && length args == length (mfParams fn) &&
                            length args == length (mfParams callee) ->
                let pairs = zip args (mfParams callee)
                    find v = [p | (OVar a,p) <- pairs, mvarEq a v, mtyEq (mvTy v) (mvTy p)]
                    matches = map find (mfParams fn)
                in if all (\xs -> length xs == 1) matches
                   then visit (fuel-1) (MFun name (map head matches) (mfRet callee) False (mfBody callee))
                   else fn
              _ -> fn
          _ -> fn
  in visit 4 root

vectorPlan :: MFun -> Str -> Int -> VectorPlan
vectorPlan fn et width =
  if width < 2 || not (elemStr et ["i64","float","double"] &&
                        all (\v -> mtyEq (mvTy v) (mfRet fn)) (mfParams fn))
     then ScalarOnly
  else
    let cap i = strAppend "%broadcast" (showInt i)
        param (i, v) = (mvName v, if i == 0 then ("%input", 1) else (cap (i-1), 0))
        initial = smFromList (map param (zipIdx (mfParams fn)))
        lit n = laneValues (replicate width n)
        value _ (OInt n) | strEq et "i64" = Just (lit n, 0)
        value _ (OFloat w k) | mtyEq (mfRet fn) (MFloat w) =
          let x = strConcat [et, " bitcast (i", showInt (fpBits w), " ", showInt k, " to ", et, ")"]
          in Just (strConcat ["<",strJoin ", " (replicate width x),">"], 5)
        value env (OVar v) = smLookup (mvName v) env
        value _ _ = Nothing
        opCode p | not (strEq et "i64") =
          let pref = if strEq et "float" then "fast.f32." else "fast.f64."
          in if strStartsWith pref p && elemStr (strDrop 9 p) ["add","sub","mul","div"]
             then strAppend "f" (strDrop 9 p) else ""
        opCode p =
          case lookupStr p [("+","add"),("-","sub"),("*","mul"),("fast.andI","and"),
                            ("fast.orI","or"),("fast.xorI","xor"),("fast.shlI","shl"),
                            ("fast.shrI","lshr"),("fast.ashrI","ashr")] of
            Just op -> op
            Nothing -> ""
        bin env acc v p a b rest =
          case (value env a, value env b) of
            (Just (x,dx), Just (y,dy)) ->
              let op = opCode p
                  shift = elemStr op ["shl","lshr","ashr"]
                  degree = if strEq op "mul" then min 5 (dx + dy)
                           else if elemStr op ["add","sub"] then max dx dy
                           else 5
                  dst = strAppend "%lane." (mvName v)
                  t = laneType et width
                  masked = strAppend dst ".mask"
                  op2 = if shift then masked else y
                  mask = strConcat [masked, " = and ", t, " ", y, ", ", lit 63]
                  ins = strConcat [dst, " = ", op, " ", t, " ", x, ", ", op2]
              in if strNull op then ScalarOnly
                 else walk (smInsert (mvName v) (dst,degree) env)
                           (ins : (if shift then mask : acc else acc)) rest
            _ -> ScalarOnly
        walk env acc [SReturn a] =
          case value env a of
            Nothing -> ScalarOnly
            Just (v,d) -> PackedPlan (reverse acc) v d
        walk env acc (SSet v rhs : rest) =
          if not (mtyEq (mvTy v) (mfRet fn)) || smMember (mvName v) env then ScalarOnly
          else case rhs of
                 RAtom a -> case value env a of
                              Just pair -> walk (smInsert (mvName v) pair env) acc rest
                              Nothing -> ScalarOnly
                 RPrim p [a,b] -> bin env acc v p a b rest
                 RPrim p [a] | strEq p "neg" -> bin env acc v "-" (OInt 0) a rest
                 _ -> ScalarOnly
        walk _ _ _ = ScalarOnly
    in walk initial [] (mfBody fn)

-- The range is nonempty. Round down relative to lo, never read a full
-- vector across the end, then hand [vend, hi) to the original callback.
vectorLoop :: Int -> Str -> Int -> Bool -> Bool -> Int -> [Str] -> Str -> IO ()
vectorLoop fd et width mapped reduce caps code value = do
  let t = laneType et width
      w = showInt width
      emit xs = hPutStrLn fd (strAppend "  " (strConcat xs))
      label s = hPutStrLn fd (strAppend s ":")
      broadcast i = mapM_ (\s -> emit [s]) (splat et width (strAppend "%broadcast" (showInt i))
                                                    (strAppend "%cap" (showInt i)))
  mapM_ broadcast [0..caps-1]
  emit ["%len = sub i64 %hi, %lo"]
  emit ["%full = and i64 %len, -", w]
  emit ["%vend = add i64 %lo, %full"]
  emit ["%short = icmp eq i64 %full, 0"]
  emit ["br i1 %short, label %tail, label %vector"]
  label "vector"
  emit ["%vi = phi i64 [ %lo, %entry ], [ %vn, %vector ]"]
  when reduce $ emit ["%va = phi ", t, " [ zeroinitializer, %entry ], [ %vb, %vector ]"]
  if mapped then do
    emit ["%vi.last = add i64 %vi, ", showInt (width-1)]
    emit ["%vi.neg = sub i64 0, %vi.last"]
    emit ["%vi.pos = select i1 %backward, i64 %vi.neg, i64 %vi"]
    emit ["%vp = getelementptr inbounds ", et, ", ptr %base, i64 %vi.pos"]
    emit ["%raw = load ", t, ", ptr %vp, align 4"]
    let lane i = strAppend "i32 " (showInt (width-i-1))
    emit ["%rev = shufflevector ", t, " %raw, ", t, " poison, <", w,
          " x i32> <", strJoin ", " (map lane [0..width-1]), ">"]
    emit ["%input = select i1 %backward, ", t, " %rev, ", t, " %raw"]
  else do
    mapM_ (\s -> emit [s]) (splat et width "%indices" "%vi")
    emit ["%input = add ", t, " %indices, ", laneValues [0..width-1]]
  mapM_ (\s -> emit [s]) code
  if reduce then emit ["%vb = add ", t, " %va, ", value]
  else do
    emit ["%vo = getelementptr inbounds ", et, ", ptr %out, i64 %vi"]
    emit ["store ", t, " ", value, ", ptr %vo, align 4"]
  emit ["%vn = add i64 %vi, ", w]
  emit ["%last = icmp eq i64 %vn, %vend"]
  emit ["br i1 %last, label %tail, label %vector"]
  label "tail"
  when reduce $ do
    emit ["%block = phi ", t, " [ zeroinitializer, %entry ], [ %vb, %vector ]"]
    emit ["%total = call i64 @llvm.vector.reduce.add.v", w, "i64(", t, " %block)"]
    emit ["%initial = add i64 %partial, %total"]
  emit ["%complete = icmp eq i64 %vend, %hi"]
  emit ["br i1 %complete, label %exit, label %loop"]
