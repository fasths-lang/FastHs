module Fhs.Derive where
import Fhs.Util
import Fhs.Syntax
import Fhs.Types
import Fhs.Dependencies

-- Generate renamed declarations so that local bindings and import aliases
-- cannot capture the methods, constructors, or private tag function.
data Stock = StockEq | StockOrd | StockShow | StockRead | StockEnum | StockBounded | StockIx | StockMarker

stockClass :: SLoc -> QName -> Stock
stockClass loc q =
  let cls = showQName q
  in if strEq cls "FastPrelude.Eq" then StockEq
     else if strEq cls "FastPrelude.Ord" then StockOrd
     else if strEq cls "FastPrelude.Show" then StockShow
     else if strEq cls "FastPrelude.Read" then StockRead
     else if strEq cls "FastPrelude.Enum" then StockEnum
     else if strEq cls "FastPrelude.Bounded" then StockBounded
     else if strEq cls "Data.Ix.Ix" then StockIx
     else if strEq cls "Data.Typeable.Typeable" || strEq cls "Data.Data.Data" then StockMarker
     else dieLoc loc (strAppend "cannot derive an instance for " cls)

hasShowSClass :: [Decl] -> Bool
hasShowSClass ds =
  let checkDecl (DClass _ _ nm _ _ members) =
        strEq nm "FastPrelude.Show" &&
        any (\m -> case m of { DSig _ nms _ _ -> elemStr "FastPrelude.showsPrec" nms; _ -> False }) members
      checkDecl _ = False
  in any checkDecl ds

data ReadStep
  = RSLit Str
  | RSCon Str
  | RSField Str
  | RSVal Str Int

buildReadChain :: SLoc -> Int -> [ReadStep] -> Expr -> Expr
buildReadChain l k [] resultExpr =
  EList l [ETuple l [resultExpr, local l (strAppend "$s" (showInt k))]]
buildReadChain l k (step : rest) resultExpr =
  let prevS = local l (strAppend "$s" (showInt k))
      nextS = strAppend "$s" (showInt (k + 1))
      cont  = buildReadChain l (k + 1) rest resultExpr
  in case step of
       RSLit tok ->
         call l "concatMap" [ELam l [PTuple l [PWild l, PVar l nextS]] cont, call l "readLit" [EStr l tok, prevS]]
       RSCon nm ->
         call l "concatMap" [ELam l [PTuple l [PWild l, PVar l nextS]] cont, call l "readConTok" [EStr l nm, prevS]]
       RSField fn ->
         call l "concatMap" [ELam l [PTuple l [PWild l, PVar l nextS]] cont, call l "readFieldTok" [EStr l fn, prevS]]
       RSVal vnm prec ->
         call l "concatMap" [ELam l [PTuple l [PVar l vnm, PVar l nextS]] cont, call l "readsPrec" [EInt l prec, prevS]]

preludeName :: Str -> QName
preludeName = QName (Just "FastPrelude")

stockMethod :: SLoc -> Str -> [Pat] -> Expr -> Decl
stockMethod loc nm ps body =
  DEqn loc (qualName "FastPrelude" nm) ps (Rhs loc [GuardedRhs loc [] body] [])

call :: SLoc -> Str -> [Expr] -> Expr
call loc nm = foldl (EApp loc) (EVar loc (preludeName nm))

local :: SLoc -> Str -> Expr
local loc nm = EVar loc (QName Nothing nm)

-- A single tag helper is shared by Eq on enumerations, Ord and Enum.
tagName :: Str -> QName
tagName ty = case splitCanonQName ty of
  QName Nothing nm -> preludeName (strAppend nm "$tag")
  QName owner nm -> QName owner (strAppend nm "$tag")

tagDecls :: SLoc -> [PConstraint] -> Str -> PType -> [ConDecl] -> [Decl]
tagDecls loc dctx ty hd cs =
  let nm = showQName (tagName ty)
      row (i, ConDecl l c fs _ _) =
        DEqn l nm [PCon l (splitCanonQName c) (map (\_ -> PWild l) fs)]
          (Rhs l [GuardedRhs l [] (EInt l i)] [])
  in DSig loc [nm] dctx (PTFun loc hd (PTCon loc (QName Nothing "Int"))) : map row (zipIdx cs)

nullary :: ConDecl -> Bool
nullary (ConDecl _ _ fs _ _) = null fs

fieldNames :: Str -> [(Maybe Str, PType)] -> [Str]
fieldNames prefix fs = map (\(i, _) -> strAppend prefix (showInt i)) (zipIdx fs)

fmtShowFieldName :: Str -> Str
fmtShowFieldName fn =
  if strLen fn > 0 && not (isAlpha (strAt fn 0) || strAt fn 0 == '_')
  then strConcat ["(", fn, ")"]
  else fn

stockMembers :: Bool -> Stock -> SLoc -> Str -> [ConDecl] -> [Decl]
stockMembers useShowS stock loc ty cs =
  let method = stockMethod loc
      var = local loc
      app = call loc
      p = PVar loc
      con = ECon loc
      true = con (QName Nothing "True")
      false = con (QName Nothing "False")
      equal = con (preludeName "EQ")
      tagged x = EApp loc (EVar loc (tagName ty)) (var x)
      tags nm = app nm [tagged "$x", tagged "$y"]
      xs = [p "$x", p "$y"]
      same combine nm (ConDecl l c fs _ _) =
        let names = fieldNames "$a" fs
            others = fieldNames "$b" fs
            pat ns = PCon l (splitCanonQName c) (map p ns)
        in method nm [pat names, pat others] (combine (zip (map var names) (map var others)))
      eqFields [] = true
      eqFields [(a,b)] = app "==" [a,b]
      eqFields ((a,b):rest) = EIf loc (app "==" [a,b]) (eqFields rest) false
      cmpFields [] = equal
      cmpFields [(a,b)] = app "compare" [a,b]
      cmpFields ((a,b):rest) =
        ECase loc (app "compare" [a,b])
          [ Alt loc (PCon loc (preludeName "EQ") []) [GuardedRhs loc [] (cmpFields rest)] []
          , Alt loc (p "$ord") [GuardedRhs loc [] (var "$ord")] [] ]
      composeAll []     = app "id" []
      composeAll [e]    = e
      composeAll (e:es) = app "." [e, composeAll es]
      showSRow (ConDecl l c fs isRec isInf) =
        let nm = qnameBase (splitCanonQName c)
            ns = fieldNames "$a" fs
            shStr s = app "showString" [EStr l s]
            shVal prec x = app "showsPrec" [EInt l prec, var x]
            body = if null fs then shStr nm
                   else if isRec then
                     let showField ((mf, _), x) =
                           let fn = case mf of { Just f -> fmtShowFieldName (qnameBase (splitCanonQName f)); Nothing -> "_" }
                           in [shStr (strAppend fn " = "), shVal 0 x]
                         fieldParts = concat (separated [shStr ", "] (map showField (zip fs ns)))
                         parts = [shStr (strAppend nm " {")] ++ fieldParts ++ [shStr "}"]
                     in app "showParen" [app ">" [var "$prec", EInt l 10], composeAll parts]
                   else if isInf && length ns == 2 then
                     let a0 = head ns
                         a1 = head (tail ns)
                         opTxt = if strAt nm 0 == ':' then strConcat [" ", nm, " "] else strConcat [" `", nm, "` "]
                         parts = [shVal 10 a0, shStr opTxt, shVal 10 a1]
                     in app "showParen" [app ">" [var "$prec", EInt l 9], composeAll parts]
                   else case getTupleArity nm of
                     Just _ ->
                       composeAll ([shStr "("] ++ separated (shStr ",") (map (shVal 0) ns) ++ [shStr ")"])
                     Nothing ->
                       let parts = shStr nm : concatMap (\x -> [shStr " ", shVal 11 x]) ns
                       in app "showParen" [app ">" [var "$prec", EInt l 10], composeAll parts]
        in method "showsPrec" [p "$prec", PCon l (splitCanonQName c) (map p ns)] body
      showRow (ConDecl l c fs isRec isInf) =
        let nm = qnameBase (splitCanonQName c)
            ns = fieldNames "$a" fs
            rendered prec = map (\x -> app "showPrec" [EInt l prec, var x]) ns
            body = if null fs then EStr l nm
                   else if isRec then
                     let showField ((mf, _), x) =
                           let fn = case mf of { Just f -> fmtShowFieldName (qnameBase (splitCanonQName f)); Nothing -> "_" }
                           in [EStr l (strAppend fn " = "), app "showPrec" [EInt l 0, var x]]
                         fieldParts = concat (separated [EStr l ", "] (map showField (zip fs ns)))
                         parts = [EStr l (strAppend nm " {")] ++ fieldParts ++ [EStr l "}"]
                     in app "showParen" [app ">" [var "$prec", EInt l 10], app "strConcat" [EList l parts]]
                   else if isInf && length ns == 2 then
                     let a0 = head ns
                         a1 = head (tail ns)
                         opTxt = if strAt nm 0 == ':' then strConcat [" ", nm, " "] else strConcat [" `", nm, "` "]
                         parts = [app "showPrec" [EInt l 10, var a0], EStr l opTxt, app "showPrec" [EInt l 10, var a1]]
                     in app "showParen" [app ">" [var "$prec", EInt l 9], app "strConcat" [EList l parts]]
                   else case getTupleArity nm of
                     Just _ -> app "strConcat" [EList l ([EStr l "("] ++ separated (EStr l ",") (rendered 0) ++ [EStr l ")"])]
                     Nothing ->
                       let parts = EStr l nm : concatMap (\s -> [EStr l " ", s]) (rendered 11)
                       in app "showParen" [app ">" [var "$prec", EInt l 10], app "strConcat" [EList l parts]]
        in method "showPrec" [p "$prec", PCon l (splitCanonQName c) (map p ns)] body
      readRow (ConDecl l c fs isRec isInf) =
        let nm = qnameBase (splitCanonQName c)
            ns = fieldNames "$a" fs
            resExpr = foldl (EApp l) (con (splitCanonQName c)) (map var ns)
            (needParen, steps) =
              if null fs then
                if strEq nm "()" then (false, [RSLit "(", RSLit ")"])
                else (false, [RSCon nm])
              else case getTupleArity nm of
                Just _ ->
                  let fSteps = concat (separated [RSLit ","] (map (\v -> [RSVal v 0]) ns))
                  in (false, [RSLit "("] ++ fSteps ++ [RSLit ")"])
                Nothing ->
                  if isRec then
                    let mkF ((mf, _), v) =
                          let fn = case mf of { Just f -> qnameBase (splitCanonQName f); Nothing -> "_" }
                          in [RSField fn, RSLit "=", RSVal v 0]
                        fSteps = concat (separated [RSLit ","] (map mkF (zip fs ns)))
                    in (app ">" [var "$prec", EInt l 10], [RSCon nm, RSLit "{"] ++ fSteps ++ [RSLit "}"])
                  else if isInf && length ns == 2 then
                    let a0 = head ns
                        a1 = head (tail ns)
                        opSteps = if strAt nm 0 == ':' then [RSCon nm] else [RSLit "`", RSCon nm, RSLit "`"]
                    in (app ">" [var "$prec", EInt l 9], [RSVal a0 10] ++ opSteps ++ [RSVal a1 10])
                  else
                    (app ">" [var "$prec", EInt l 10], RSCon nm : map (\v -> RSVal v 11) ns)
            inner = ELam l [PVar l "$s0"] (buildReadChain l 0 steps resExpr)
        in app "readParen" [needParen, inner, var "$s"]
      joinReads []     = EList loc []
      joinReads [e]    = e
      joinReads (e:es) = app "++" [e, joinReads es]
      bound nm (ConDecl l c fs _ _) =
        method nm [] (foldl (EApp l) (con (splitCanonQName c)) (map (\_ -> app nm []) fs))
      enumRow (i, ConDecl l c _ _ _) = method "toEnum" [PInt l i] (con (splitCanonQName c))
  in case stock of
       StockMarker -> []
       _ ->
         if null cs then dieLoc loc (strAppend "cannot derive an instance for empty data type " ty)
         else case stock of
           StockEq ->
             if length cs > 1 && all nullary cs then [method "==" xs (tags "==")]
             else map (same eqFields "==") cs ++ (if length cs > 1 then [method "==" [PWild loc, PWild loc] false] else [])
           StockOrd ->
             if length cs == 1 then map (same cmpFields "compare") cs
             else map (same cmpFields "compare") (filter (\c -> not (nullary c)) cs) ++ [method "compare" xs (tags "compare")]
           StockShow ->
             if useShowS then map showSRow cs
             else method "show" [p "$x"] (app "showPrec" [EInt loc 0, var "$x"]) : map showRow cs
           StockRead ->
             [method "readsPrec" [p "$prec", p "$s"] (joinReads (map readRow cs))]
           StockEnum ->
             if all nullary cs then
               method "fromEnum" [p "$x"] (tagged "$x") : map enumRow (zipIdx cs) ++
                 [method "toEnum" [PWild loc] (app "panic" [EStr loc (strAppend "toEnum out of range for " ty)])]
             else dieLoc loc "deriving Enum requires constructors with no fields"
           StockBounded ->
             if length cs == 1 || all nullary cs then [bound "minBound" (head cs), bound "maxBound" (last cs)]
             else dieLoc loc "deriving Bounded requires an enumeration or a single constructor"
           StockIx ->
             let ixMethod nm ps body = DEqn loc (qualName "Data.Ix" nm) ps (Rhs loc [GuardedRhs loc [] body] [])
                 ixCall nm = foldl (EApp loc) (EVar loc (QName (Just "Data.Ix") nm))
             in if all nullary cs then
                  let fromTagAlts =
                        map (\(i, ConDecl cl c _ _ _) -> Alt cl (PInt cl i) [GuardedRhs cl [] (con (splitCanonQName c))] []) (zipIdx cs) ++
                        [Alt loc (PWild loc) [GuardedRhs loc [] (app "panic" [EStr loc (strAppend "Ix.range out of bounds for " ty)])] []]
                      fromTagLam = ELam loc [p "$k"] (ECase loc (var "$k") fromTagAlts)
                      rangeBody = app "map" [fromTagLam, app "enumFromTo" [tagged "$l", tagged "$u"]]
                      inRangeBody = app "&&" [app "<=" [tagged "$l", tagged "$x"], app "<=" [tagged "$x", tagged "$u"]]
                      unsafeIdxBody = app "-" [tagged "$x", tagged "$l"]
                  in [ ixMethod "range" [PTuple loc [p "$l", p "$u"]] rangeBody
                     , ixMethod "unsafeIndex" [PTuple loc [p "$l", p "$u"], p "$x"] unsafeIdxBody
                     , ixMethod "inRange" [PTuple loc [p "$l", p "$u"], p "$x"] inRangeBody
                     ]
                else if length cs == 1 then
                  case head cs of
                    ConDecl cl c fs _ _ ->
                      let ls = fieldNames "$l" fs
                          us = fieldNames "$u" fs
                          xs' = fieldNames "$x" fs
                          vs' = fieldNames "$v" fs
                          patC ns = PCon cl (splitCanonQName c) (map p ns)
                          conApp = foldl (EApp cl) (con (splitCanonQName c)) (map var vs')
                          mkRange [] [] [] = EList loc [conApp]
                          mkRange (l0:lr) (u0:ur) (v0:vr) =
                            app "concatMap" [ELam loc [p v0] (mkRange lr ur vr), ixCall "range" [ETuple loc [var l0, var u0]]]
                          mkRange _ _ _ = EList loc []
                          mkInRange [] [] [] = true
                          mkInRange [l0] [u0] [x0] = ixCall "inRange" [ETuple loc [var l0, var u0], var x0]
                          mkInRange (l0:lr) (u0:ur) (x0:xr) =
                            app "&&" [ixCall "inRange" [ETuple loc [var l0, var u0], var x0], mkInRange lr ur xr]
                          mkInRange _ _ _ = true
                          mkIdx (Just acc) [] [] [] = acc
                          mkIdx Nothing    [] [] [] = EInt loc 0
                          mkIdx acc (l0:lr) (u0:ur) (x0:xr) =
                            let cur = ixCall "unsafeIndex" [ETuple loc [var l0, var u0], var x0]
                                acc1 = case acc of
                                         Nothing -> cur
                                         Just prev -> app "+" [app "*" [prev, ixCall "unsafeRangeSize" [ETuple loc [var l0, var u0]]], cur]
                            in mkIdx (Just acc1) lr ur xr
                          mkIdx (Just acc) _ _ _ = acc
                          mkIdx Nothing _ _ _ = EInt loc 0
                      in [ ixMethod "range" [PTuple loc [patC ls, patC us]] (mkRange ls us vs')
                         , ixMethod "unsafeIndex" [PTuple loc [patC ls, patC us], patC xs'] (mkIdx Nothing ls us xs')
                         , ixMethod "inRange" [PTuple loc [patC ls, patC us], patC xs'] (mkInRange ls us xs')
                         ]
                else dieLoc loc "deriving Ix requires an enumeration or a single constructor"
           StockMarker -> []

separated :: a -> [a] -> [a]
separated _ [] = []
separated sep (x:xs) = x : concatMap (\y -> [sep, y]) xs

-- A direct final self field is already a tail call. For branching trees
-- and lists of children, emit a first-order worker for each group of
-- fields up to the next descent. Only the exact instance head can be
-- put on this homogeneous work list.
recursiveEq :: TypeEnv -> Ty -> SLoc -> [ConDecl] -> Maybe Decl
recursiveEq te self loc cs =
  let kind (_,t) =
        let ft = expandTy loc te (ptypeToTy t)
        in if tyEq ft self then 1 else if tyEq ft (TCon tyConList [self]) then 2 else 0
      needs [] = False
      needs (f:fs) = kind f == 2 || (kind f == 1 && not (null fs)) || needs fs
      var = local loc
      con nm = ECon loc (preludeName nm)
      app nm = foldl (EApp loc) (con nm)
      cons h t = EApp loc (EApp loc (ECon loc (QName Nothing ":")) h) t
      ok jobs = app "Just" [jobs]
      bad = con "Nothing"
      worker ps body = DEqn loc "$eqStep" ps (Rhs loc [GuardedRhs loc [] body] [])
      row (ConDecl l c fs _ _) =
        let left = fieldNames "$a" fs
            right = fieldNames "$b" fs
            pat name ns = PAs l name (PCon l (splitCanonQName c) (map (PVar l) ns))
            args i = [PInt l i,pat "$left" left,pat "$right" right,PVar l "$rest"]
            rest = var "$rest"
            fields _ [] = (ok rest,[])
            fields i ((f,(a,b)):more) =
              if kind f == 0 then
                let (next,rows) = fields (i+1) more
                in (EIf l (call l "==" [var a,var b]) next bad,rows)
              else
                let child = if kind f == 1 then app "CheckFields" [EInt l 0,var a,var b]
                            else app "CheckChildren" [var a,var b]
                    resume = app "CheckFields" [EInt l (i+1),var "$left",var "$right"]
                in if null more then (ok (cons child rest),[])
                   else (ok (cons child (cons resume rest)),stages (i+1) more)
            stages i items = let (body,rows) = fields i items in worker (args i) body : rows
        in stages 0 (zip fs (zip left right))
      fallback = worker (replicate 4 (PWild loc)) bad
  in if any (\(ConDecl _ _ fs _ _) -> needs fs) cs then
       Just (stockMethod loc "==" [PVar loc "$x",PVar loc "$y"]
         (ELet loc (concatMap row cs ++ [fallback])
           (call loc "derivedEq" [var "$eqStep",var "$x",var "$y"])))
     else Nothing

-- Field obligations are reduced together after all instance heads are known.
type DerivedInstance = (Decl, [Ty])

deriveType :: Bool -> TypeEnv -> SLoc -> [PConstraint] -> Str -> [Str] -> [ConDecl] -> Deriving -> ([Decl], [DerivedInstance])
deriveType useShowS te loc dctx ty vs cs ds =
  let hd = foldl (PTApp loc) (PTCon loc (splitCanonQName ty)) (map (PTVar loc) vs)
      fields = concatMap (\(ConDecl l _ fs _ _) -> map (\(_, f) -> expandTy l te (ptypeToTy f)) fs) cs
      make (l, q) =
        let st = stockClass l q
            obs = case st of { StockMarker -> []; _ -> fields }
            ictx = case st of { StockMarker -> []; _ -> dctx }
            ordinary = stockMembers useShowS st l ty cs
            members = case st of
              StockEq -> case recursiveEq te (ptypeToTy hd) l cs of
                Just eq -> [eq]
                Nothing -> ordinary
              _ -> ordinary
        in (DInstance l ictx q [hd] members, obs)
      needsTag (_, q) = case stockClass loc q of
        StockEnum -> True
        StockOrd -> length cs > 1
        StockEq -> length cs > 1 && all nullary cs
        StockIx -> all nullary cs
        _ -> False
  in (if any needsTag ds then tagDecls loc dctx ty hd cs else [], map make ds)

deriveDecl :: Bool -> TypeEnv -> Decl -> ([Decl], [DerivedInstance])
deriveDecl _ _ (DData _ _ _ _ _ []) = ([], [])
deriveDecl _ _ (DNewtype _ _ _ _ _ []) = ([], [])
deriveDecl useShowS te (DData loc dctx ty vs cs ds) = deriveType useShowS te loc dctx ty vs cs ds
deriveDecl useShowS te (DNewtype loc dctx ty vs c ds) = deriveType useShowS te loc dctx ty vs [c] ds
deriveDecl _ _ _ = ([], [])

-- Bool and tuples have wired-in constructors. Give them stock Prelude
-- instances through the same path. Tuple arities come from program syntax.
deriveBuiltins :: Bool -> TypeEnv -> [Decl] -> [([Decl], [DerivedInstance])]
deriveBuiltins useShowS te ds =
  let classes = foldr (\d acc -> case d of { DClass _ _ nm _ _ _ -> nm : acc; _ -> acc }) [] ds
      requests names = map (\nm -> (noLoc, preludeName nm))
                         (filter (\nm -> elemStr (qualName "FastPrelude" nm) classes) names)
      stock = requests ["Eq", "Ord", "Show", "Read", "Bounded"]
      enumeration = stock ++ requests ["Enum"]
      boolean = deriveType useShowS te noLoc [] "Bool" [] [ConDecl noLoc "False" [] False False, ConDecl noLoc "True" [] False False] enumeration
      tuple n =
        let nm = tupleConName n
            vs = map (\i -> strAppend "$t" (showInt i)) [1..n]
        in deriveType useShowS te noLoc [] nm vs [ConDecl noLoc nm (map (\v -> (Nothing, PTVar noLoc v)) vs) False False] (if n == 0 then enumeration else stock)
      arities = foldr (\nm acc -> case getTupleArity nm of { Just n -> n : acc; Nothing -> acc }) [] (collectDeclsDeps ds)
  in if null enumeration then [] else boolean : map tuple arities
