module Fhs.Effects where
import Fhs.Util
import Fhs.StrMap
import Fhs.IntMap
import Fhs.Syntax
import Fhs.Types
import Fhs.Desugar
import Fhs.Loader (modNameToRelPaths)
import Fhs.EffectLib (libraryEffectMask, libraryRowPolymorphic)

-- Rows join named labels with skolem variables. Unrestricted IO is
-- distinct from even the union of all currently known labels.
data Bound = Bound Int [Str]
data Inclusion = Inclusion SLoc Ty Ty
data RowState = RowState Int [Inclusion]
type EffectSigs = StrMap Scheme
type RowEnv = [(Str, Scheme)]

effectRow :: Int -> [Ty] -> Ty
effectRow bits [v] | bits == 0 = v
effectRow bits tails =
  let labels = filter (\s -> andI bits (effectLabelBit s) /= 0) effectLabelNames
  in TCon "$Row" (map (\s -> TCon (strAppend "$" s) []) labels ++ tails)

-- An earlier -i directory cannot inherit installed library grants.
installedSource :: Str -> Str -> SLoc -> Bool
installedSource prefix g (SLoc file _ _) =
  case qnameMod (splitCanonQName g) of
    Nothing -> False
    Just name ->
      let (rel, _) = modNameToRelPaths name
      in not (strNull prefix) && strEq (strAppend prefix rel) file

rowVariables :: Ty -> [Str]
rowVariables (TCon "$Effect" (r:ts)) = freeTyVarsTy r ++ concatMap rowVariables ts
rowVariables (TCon _ ts) = concatMap rowVariables ts
rowVariables (TFun a b) = rowVariables a ++ rowVariables b
rowVariables (TApp a b) = rowVariables a ++ rowVariables b
rowVariables _ = []

eraseScheme :: Scheme -> Scheme
eraseScheme sc@(Scheme vs ctx ty) =
  if not (elemStr "$Effect" (collectTConNames ty)) then sc
  else
    let rows = rowVariables ty
    in Scheme (filter (\v -> not (elemStr v rows)) vs) ctx (eraseEffects ty)

-- Callbacks share a fresh tail. Only the result adds fixed labels.
refineScheme :: Str -> Scheme -> Scheme
refineScheme g sc@(Scheme vs ctx ty) =
  let mask = libraryEffectMask g
      poly = libraryRowPolymorphic g
      tails = if poly then [TVar "$e"] else []
      callback (TCon "FastPrelude.IO" [a]) = TCon "$Effect" [effectRow 0 tails, a]
      callback (TFun a b) = TFun a (callback b)
      callback t = t
      grant (TFun a b) = TFun (if poly then callback a else a) (grant b)
      grant (TCon "FastPrelude.IO" [a]) = TCon "$Effect" [effectRow mask tails, a]
      grant _ = die (strAppend "invalid library effect contract for " g)
  in if mask < 0 then sc
     else Scheme (vs ++ if poly then ["$e"] else []) ctx (grant ty)

-- Never recover an effect from a World representation. Keep the full
-- surface contracts alongside the type shapes used for HM inference.
effectTables :: Str -> Tables -> (Tables, EffectSigs)
effectTables prefix (Tables te sigs fs ps cs ds ce fo md ex) =
  let prepare (t, rows) (g, sc@(Scheme _ _ ty)) =
        if not (hasAction ty) then (t, rows)
        else
          let r = case smLookup g fs of
                    Just (loc, _) | installedSource prefix g loc -> refineScheme g sc
                    _ -> case smLookup g ps of
                           Just p | elemStr p ["fast.f32.read","fast.f64.read","fast.f32.print","fast.f64.print"] -> refineScheme g sc
                           _ -> sc
              t1 = if elemStr "$Effect" (collectTConNames ty) then smInsert g (eraseScheme sc) t else t
          in (t1, smInsert g r rows)
      (erased, contracts) = foldl prepare (sigs, smEmpty) (smToList sigs)
      exports = map (\(l,c,n,t) -> (l,c,n,eraseEffects t)) ex
  in (Tables te erased fs ps cs ds ce fo md exports, contracts)

-- Check before dead definitions can be discarded. A pure call through
-- the C ABI must be an exact re-import of this program's own pure export.
checkBoundaries :: Str -> [Module] -> Tables -> Tables
checkBoundaries prefix mods tbl =
  let te = tblTypeEnv tbl
      sig l g = case lookupSig tbl g of
                  Just sc -> sc
                  Nothing -> dieLoc l (strAppend "missing signature for " g)
      exported ent ty (_, sym, g, t) =
        strEq sym ent && tyEq t ty && smMember g (tblFcns tbl) && not (smMember g (tblPrims tbl))
      -- A local C alias cannot advertise fewer effects than its exported
      -- entry point. Check aliases even when specialization never reaches them.
      match loc target declared =
        if not (tyEq (eraseEffects target) (eraseEffects declared))
        then dieLoc loc "conflicting foreign signatures"
        else checkContract loc target declared
      result t = snd (tyArrows t)
      payload (TCon "$Effect" [_,a]) = a
      payload (TCon "FastPrelude.IO" [a]) = a
      payload t = t
      -- Raw pointers can be cast or reconstructed from an address. Without
      -- provenance, any effectful local export can be re-entered dynamically.
      dynamic loc ty =
        case ty of
          TFun (TCon "Foreign.Ptr.FunPtr" [callback]) call ->
            let (params, ret) = tyArrows call
                expected = if hasAction (result callback) then call else mkTFun params (payload ret)
                _ = match loc callback expected
                checkTarget _ (_, _, _, t) =
                  let out = result t
                  in if hasAction out then checkContract loc out ret else ()
            in foldl checkTarget () (tblForeignExports tbl)
          _ -> dieLoc loc "foreign import dynamic requires FunPtr as first argument"
      checkAlias loc ent ty _ (_, sym, _, target) =
        if strEq ent sym then match loc target ty
        else if strStartsWith "&" ent && strEq (strDrop 1 ent) sym then
          case ty of
            TCon "Foreign.Ptr.FunPtr" [t] -> match loc target t
            _ -> dieLoc loc "foreign export address requires a matching FunPtr"
        else ()
      imported loc ent g pt =
        let ty = expandTy loc te (ptypeToTy pt)
            Scheme _ _ finalTy = sig loc g
            (args, res) = tyArrows ty
            address = null args && case res of
              TCon "Foreign.Ptr.Ptr" [_] -> True
              TCon "Foreign.Ptr.FunPtr" [_] -> True
              _ -> False
            allowed = if strStartsWith "&" ent then address else case res of
              TCon "FastPrelude.IO" [_] -> True
              TCon "$Effect" [row, _] -> andI (rowBits row) 128 /= 0 && null (freeTyVarsTy row)
              _ -> any (exported ent ty) (tblForeignExports tbl)
        in if not (tyEq ty finalTy) || smMember g (tblFcns tbl) then dieLoc loc "conflicting foreign signatures"
           else if not allowed then dieLoc loc "foreign import requires Effect [Foreign] or IO"
           else if strEq ent "dynamic" then dynamic loc ty
           else foldl (checkAlias loc ent ty) () (tblForeignExports tbl)
      nested _ d@(DEqn loc _ _ _) =
        case isPrimDecl d of
          Just (_, p) -> dieLoc loc (strConcat ["primitive '", p, "' is not supported in class or instance methods"])
          Nothing -> ()
      nested _ _ = ()
      check (DForeignImport loc _ ent g pt) = imported loc ent g pt
      check d@(DEqn loc g _ _) =
        case isPrimDecl d of
          Nothing -> ()
          Just (_, p) ->
            let Scheme vs ctx ty = sig loc g
                ok = (strEq p "fast.hostPlatform" && tyEq ty (TFun tyWorld tyInt)) ||
                     (strEq p "fast.decimalBits" && tyEq ty (mkTFun [tyInt, tyStr] tyInt))
            in if installedSource prefix g loc || (ok && null vs && null ctx) then ()
               else dieLoc loc (strConcat ["primitive '", p, "' is not supported outside the installed library"])
      check _ = ()
      checkModule (Module loc name _ _ items) =
        if strEq name "FastPrelude" && not (installedSource prefix "FastPrelude.IO" loc)
        then dieLoc loc "cannot replace the trusted FastPrelude"
        else
          let trusted = installedSource prefix (qualName name "module") loc
              member _ (DClass _ _ _ _ _ ds) = if trusted then () else foldl nested () ds
              member _ (DInstance _ _ _ _ ds) = if trusted then () else foldl nested () ds
              member _ d = check d
          in foldl member () items
      _ = foldl (\_ m -> checkModule m) () mods
  in tbl

-- Each edge transfers only capabilities not already in the target.
-- Bit 9 is reserved: 1023 denotes opaque, unrestricted IO.
rowRemainder :: Int -> Int -> Int
rowRemainder actual allowed =
  if allowed == 1023 then 0
  else if actual == 1023 then 1023
  else andI actual (xorI 511 allowed)

joinBound :: Bound -> Bound -> Bound
joinBound (Bound a xs) (Bound b ys) =
  if a == 1023 || b == 1023 then Bound 1023 []
  else Bound (orI a b) (foldl (\rs v -> if elemStr v rs then rs else v:rs) xs ys)

lookupLower :: IntMap Bound -> Int -> Bound
lookupLower env k =
  case imLookup k env of
    Just b -> b
    Nothing -> Bound 0 []

rowLower :: IntMap Bound -> Ty -> Bound
rowLower env (TMeta m) = lookupLower env m
rowLower _ (TVar v) = Bound 0 [v]
rowLower _ (TCon "$Top" []) = Bound 1023 []
rowLower env (TCon "$Row" xs) = foldl (\b x -> joinBound b (rowLower env x)) (Bound 0 []) xs
rowLower _ t@(TCon _ []) =
  let b = rowBits t
  in if b == 0 then die (strAppend "invalid effect label " (showTy t)) else Bound b []
rowLower _ t = die (strAppend "invalid effect row " (showTy t))

boundTy :: Bound -> Ty
boundTy (Bound n vs) = if n == 1023 then TCon "$Top" [] else effectRow n (map TVar vs)

missingBound :: Bound -> Bound -> Bound
missingBound (Bound a xs) (Bound b ys) =
  Bound (rowRemainder a b) (if b == 1023 then [] else filter (\v -> not (elemStr v ys)) xs)

closeRows :: IntMap Bound -> [Inclusion] -> IntMap Bound
closeRows seed constraints =
  let grow (changed, env) (Inclusion loc a b) =
        case freeMetasTy b of
          [] -> (changed, env)
          [k] ->
            let old@(Bound before vs) = lookupLower env k
                need = missingBound (rowLower env a) (rowLower env b)
                new@(Bound after ws) = joinBound old need
            in if before == after && length vs == length ws then (changed, env)
               else (True, imInsert k new env)
          _ -> dieLoc loc "ambiguous effect row inference"
      loop env =
        let (changed, env1) = foldl grow (False, env) constraints
        in if changed then loop env1 else env1
  in loop seed

solveRows :: [Inclusion] -> IntMap Bound
solveRows constraints =
  let validate env _ (Inclusion loc a b) =
        let left = rowLower env a
            right = rowLower env b
            Bound bits vs = missingBound left right
            describe x = case x of
                           Bound 1023 _ -> "unrestricted IO"
                           _ -> strAppend "Effect " (showTy (boundTy x))
        in if bits == 0 && null vs then ()
           else dieLoc loc (strConcat ["effect mismatch: ", describe left, " is not a subset of ", describe right])
      bounds = closeRows imEmpty constraints
      _ = foldl (validate bounds) () constraints
  in bounds

-- Every HM occurrence of a monad constructor gets a row. Instantiating
-- a quantified m once (including in (>>=), mapM and liftA2) shares the
-- *same* row at all occurrences of m, so a continuation contributes too.
freshShape :: Bool -> Bool -> Ty -> RowState -> (Ty, RowState)
freshShape infer negative t st =
  if not (hasAction t) then (t, st)
  else case t of
    TCon "FastPrelude.IO" args ->
      let RowState n cs = st
          r = if infer && negative then TVar (strAppend "$row" (showInt n)) else TMeta n
          (as, st1) = freshShapes infer negative args (RowState (n+1) cs)
      in (TCon "$Effect" (r:as), st1)
    TCon c ts ->
      let (xs, st1) = freshShapes infer negative ts st
      in (TCon c xs, st1)
    TFun a b ->
      let (x, st1) = freshShape infer (not negative) a st
          (y, st2) = freshShape infer negative b st1
      in (TFun x y, st2)
    TApp a b ->
      let (x, st1) = freshShape infer negative a st
          (y, st2) = freshShape infer negative b st1
      in (mkTApp x y, st2)
    _ -> (t, st)

freshShapes :: Bool -> Bool -> [Ty] -> RowState -> ([Ty], RowState)
freshShapes _ _ [] st = ([], st)
freshShapes infer neg (t:ts) st =
  let (x, st1) = freshShape infer neg t st
      (xs, st2) = freshShapes infer neg ts st1
  in (x:xs, st2)

instantiateRows :: Scheme -> [Ty] -> RowState -> (Ty, RowState)
instantiateRows (Scheme vs ctx ty) ts st =
  let rows = nubStr (rowVariables ty)
      bind (acc, RowState n cs) v = ((v, TMeta n):acc, RowState (n+1) cs)
      (rowSub, st1) = foldl bind ([], st) (filter (\v -> elemStr v vs) rows)
      shapes = if null rows || length ts /= length vs then ts else map snd (filter (\(v,_) -> not (elemStr v rows)) (zip vs ts))
      vars = if null rows then vs else filter (\v -> not (elemStr v rows)) vs
      -- A user-defined class (including MonadIO) can supply an arbitrary
      -- IO-producing method. Only the sealed Prelude instances preserve
      -- the row of the actions they combine.
      opaque (IsIn cls types) =
        if elemStr cls ["FastPrelude.Monad", "FastPrelude.Applicative",
                        "FastPrelude.Functor", "FastPrelude.MonadFail"]
        then [] else concatMap freeTyVarsTy types
      blocked = concatMap opaque ctx
      adapt (acc, s) (v,t) =
        if elemStr v blocked then ((v,t):acc, s)
        else let (a,s1) = freshShape False False t s in ((v,a):acc, s1)
      (args, st2) = foldl adapt ([], st1) (zip vars shapes)
  in (substTy (rowSub ++ args) ty, st2)

-- Generalize a local lambda once, without duplicating its constraint
-- graph at every application. Prove the summary with fresh rigid inputs.
-- A reference to a row outside the lambda keeps the binding monomorphic:
-- reads and writes of captured mutable state must still share a row.
localRows :: Scheme -> Exp -> RowState -> RowState -> Scheme
localRows sc@(Scheme vs ctx t) (Exp _ _ (CLam _ _ _ _)) (RowState lo before) (RowState hi after) =
  let inputs = nubInt (concatMap freeMetasTy (fst (tyArrows t)))
      outer ty = any (\k -> k < lo || k >= hi) (freeMetasTy ty)
      captured (Inclusion _ a b) = outer a || outer b
      name k = strAppend "$localRow" (showInt k)
      add env k = imInsert k (Bound 0 [name k]) env
      valid env (Inclusion _ a b) =
        let Bound bits tails = missingBound (rowLower env a) (rowLower env b)
        in bits == 0 && null tails
  in if lo == hi || null inputs || outer t then sc
     else let edges = take (length after - length before) after
          in if any captured edges then sc
             else let env = closeRows (foldl add imEmpty inputs) edges
                  in if all (valid env) edges
                     then Scheme (vs ++ map name inputs) ctx (freezeRows env t)
                     else sc
localRows sc _ _ _ = sc

-- Contravariant function arguments, covariant action results. Ordinary
-- data parameters are invariant: a Ref may be both read and written.
requireFlow :: SLoc -> Ty -> Ty -> RowState -> RowState
requireFlow loc src dst st =
  let action r as s bs (RowState n cs) =
        let st1 = if tyEq r s || tyEq s (TCon "$Top" []) then RowState n cs
                  else RowState n (Inclusion loc r s:cs)
        in foldl (\z (a,b) -> requireFlow loc a b z) st1 (zip as bs)
      invariant z (a,b) = requireFlow loc b a (requireFlow loc a b z)
      top = TCon "$Top" []
  in if not (hasAction src || hasAction dst) then st
     else case (src, dst) of
       (TFun a b, TFun x y) -> requireFlow loc b y (requireFlow loc x a st)
       (TCon "$Effect" (r:as), TCon "$Effect" (s:bs)) -> action r as s bs st
       (TCon "FastPrelude.IO" as, TCon "$Effect" (s:bs)) -> action top as s bs st
       (TCon "$Effect" (r:as), TCon "FastPrelude.IO" bs) -> action r as top bs st
       (TCon "FastPrelude.IO" as, TCon "FastPrelude.IO" bs) -> action top as top bs st
       (TCon c as, TCon d bs) | strEq c d && length as == length bs ->
         foldl invariant st (zip as bs)
       (TApp a b, TApp x y) -> invariant (invariant st (a,x)) (b,y)
       _ -> dieLoc loc (strConcat ["inconsistent effect shapes: ", showTy src, " vs ", showTy dst])

freezeRows :: IntMap Bound -> Ty -> Ty
freezeRows env t =
  case t of
    TCon "$Effect" (r:args) ->
      let as = map (freezeRows env) args
          b@(Bound n _) = rowLower env r
      in if n == 1023 then TCon "FastPrelude.IO" as else TCon "$Effect" (boundTy b:as)
    TCon c ts -> TCon c (map (freezeRows env) ts)
    TFun a b -> TFun (freezeRows env a) (freezeRows env b)
    TApp a b -> mkTApp (freezeRows env a) (freezeRows env b)
    _ -> t

hasWorld :: Ty -> Bool
hasWorld (TCon c ts) = strEq c tyConWorld || any hasWorld ts
hasWorld (TFun a b) = hasWorld a || hasWorld b
hasWorld (TApp a b) = hasWorld a || hasWorld b
hasWorld _ = False

-- Analyze typed Core before any specialization, dead code elimination or
-- fusion. The World constructor and the IO destructor are not user-level
-- ways to manufacture a pure value. Raw operations can only run under IO.
checkAction :: Tables -> EffectSigs -> RowEnv -> Bool -> Exp -> RowState -> (Ty, RowState)
checkAction tbl sigs env inside (Exp ty loc node) st =
  let go = checkAction tbl sigs env inside
      localScheme x = case lookupStr x env of
                        Just sc -> sc
                        Nothing -> dieLoc loc (strAppend "unbound effect local " x)
      visit s arg = snd (go arg s)
      branch result s b =
        let (bt, s1) = go b s
        in requireFlow (eLoc b) bt result s1
      extend (x, t) = (x, Scheme [] [] t)
      context (Exp _ _ (CAnnPoly _ ps _ rhs)) = (ps, rhs)
      context e = ([], e)
      checkRec defs body =
        let prep (bs, s) (x, vs, e) =
              let (ctx, rhs) = context e
                  (t, s1) = case rhs of
                              Exp _ _ (CAnn ann _) -> (ann, s)
                              _ -> freshShape False False (eTy rhs) s
              in ((x, Scheme vs ctx t):bs, s1)
            (bindings, s0) = foldl prep ([], st) defs
            rec = checkAction tbl sigs (bindings ++ env) inside
            step s ((_, Scheme _ _ dst), (_, _, rhs)) =
              let (actual, s1) = rec rhs s
              in requireFlow (eLoc rhs) actual dst s1
            s2 = foldl step s0 (zip (reverse bindings) defs)
        in rec body s2
  in case node of
    CVar x ->
      if not inside && hasWorld ty then dieLoc loc "World escapes its IO scope"
      else case localScheme x of
             Scheme [] _ t -> (t, st)
             sc -> instantiateRows sc [] st
    CLocalInst x ts ->
      if (not inside && hasWorld ty) || any hasWorld ts then dieLoc loc "World escapes its IO scope"
      else if hasAction ty then instantiateRows (localScheme x) ts st else (ty, st)
    CGlobal g ts ->
      if hasWorld ty && (not inside || any hasWorld ts ||
          not (smMember g (tblPrims tbl) || strEq g "FastPrelude.unIO")) then
        dieLoc loc (strAppend "raw World operation outside an IO constructor: " g)
      else if not (hasAction ty) then (ty, st)
      else case smLookup g sigs of
        Just sc -> instantiateRows sc ts st
        Nothing ->
          case lookupSig tbl g of
            Just sc -> instantiateRows sc ts st
            Nothing -> dieLoc loc (strAppend "missing effect signature " g)
    CCon c ts ->
      if strEq c "FastPrelude.World" then dieLoc loc "World cannot be constructed in user code"
      else if any hasWorld ts || (not (strEq c "FastPrelude.IO") && hasWorld ty)
           then dieLoc loc "World escapes its IO scope"
      else if not (hasAction ty) then (ty, st)
      else case lookupConInfo tbl c of
        Just ci ->
          let (args, s1) = freshShapes False False ts st
          in (constructorType (tblTypeEnv tbl) ci args, s1)
        Nothing -> dieLoc loc (strAppend "unknown effect constructor " c)
    CAnn ann inner ->
      let (actual, s1) = go inner st
      in (ann, requireFlow loc actual ann s1)
    CAnnPoly _ _ _ inner -> go inner st
    CApp f args ->
      let (fn, s1) = go f st
          -- Passing the token to a polymorphic helper could close over it
          -- in a pure function. Only a direct World worker consumes it.
          _ = if inside && any (\e -> hasWorld (eTy e)) args then
                case f of
                  Exp _ _ (CCon "FastPrelude.IO" _) -> ()
                  Exp _ _ (CGlobal _ _) -> ()
                  _ -> if tyEq (eTy (last args)) tyWorld && not (any (\e -> hasWorld (eTy e)) (init args)) && not (isFunTy ty)
                       then () else dieLoc loc "World cannot be captured in a pure callback"
              else ()
          raw = case f of
                  Exp _ _ (CCon "FastPrelude.IO" _) -> True
                  _ -> inside
          apply (TFun arg res, s) e =
            let (actual, s2) = checkAction tbl sigs env raw e s
            in (res, requireFlow (eLoc e) actual arg s2)
          apply (bad, _) _ = dieLoc loc (strAppend "non-function in effect inference: " (showTy bad))
      in if hasAction fn then foldl apply (fn, s1) args else (ty, foldl visit s1 args)
    CLam _ _ params body ->
      let _ = if any (\(_,t) -> hasWorld t && not (tyEq t tyWorld)) params
              then dieLoc loc "World cannot be a higher-order parameter" else ()
          (ps, s1) = freshShapes False False (map snd params) st
          env1 = map extend (zip (map fst params) ps) ++ env
          inWorld = inside && not (null ps) && tyEq (last ps) tyWorld
          (b, s2) = checkAction tbl sigs env1 inWorld body s1
      in (mkTFun ps b, s2)
    CLet x rhs body ->
      let (t, s1) = go rhs st
          sc = localRows (Scheme [] [] t) rhs st s1
      in checkAction tbl sigs ((x,sc):env) inside body s1
    CLetPoly _ x vs rhs body ->
      let (ctx, e) = context rhs
          (t, s1) = go e st
          sc = localRows (Scheme vs ctx t) e st s1
      in checkAction tbl sigs ((x,sc):env) inside body s1
    CLetRec _ defs body -> checkRec (map (\(x,e) -> (x,[],e)) defs) body
    CLetRecPoly _ defs body -> checkRec defs body
    CIf cond yes no ->
      let (res, s1) = freshShape False False ty (visit st cond)
      in (res, branch res (branch res s1 yes) no)
    CCase scrut x alts def ->
      let (scr, s1) = go scrut st
          (res, s2) = freshShape False False ty s1
          alt s (c, fields, b) =
            if strEq c "FastPrelude.IO" then dieLoc loc "IO actions cannot be deconstructed in user code"
            else
              let fieldTypes = case (lookupConInfo tbl c, scr) of
                    (Just ci, TCon _ ts) -> map (substTy (zip (ciTyVars ci) ts)) (ciFields ci)
                    _ -> map snd fields
                  env1 = map extend (zip (map fst fields) fieldTypes) ++ (extend (x, scr):env)
                  (actual, s3) = checkAction tbl sigs env1 inside b s
              in requireFlow (eLoc b) actual res s3
          s4 = foldl alt s2 alts
      in (res, case def of { Just d -> branch res s4 d; Nothing -> s4 })
    CTrap _ -> freshShape False False ty st
    _ -> (ty, st)

-- Only inferred inputs may be restricted by a closed callee contract.
-- Intersect every upper bound reached by each provisional variable, then
-- solve and validate the complete graph again with those substitutions.
-- A user-written universally quantified row always stays rigid.
restrictInputs :: [Inclusion] -> [(Str, Ty)]
restrictInputs edges =
  let preliminary = closeRows imEmpty edges
      restrict m (Inclusion _ a b) =
        let Bound bits vs = rowLower preliminary b
            Bound _ needs = rowLower preliminary a
            narrow acc v =
              if not (strStartsWith "$row" v) then acc
              else let cap = case smLookup v acc of
                               Just old -> andI old bits
                               Nothing -> bits
                   in smInsert v cap acc
        in if bits == 1023 || not (null vs) then m else foldl narrow m needs
      caps = foldl restrict smEmpty edges
  in map (\(name,bits) -> (name, effectRow bits [])) (smToList caps)

-- Unsigned functions in one SCC share provisional rows, including
-- back-edges. Named signatures are checked independently.
checkActionGroup :: Tables -> EffectSigs -> [(Str, Scheme, Exp)] -> EffectSigs
checkActionGroup tbl sigs defs =
  let prepare (rows, s) (g, Scheme vs ctx ty, _) =
        if smMember g sigs || not (hasAction ty) then (rows, s)
        else let (shape, s1) = freshShape True False ty s
             in (smInsert g (Scheme vs ctx shape) rows, s1)
      (pending, start) = foldl prepare (sigs, RowState 0 []) defs
      check s (g, Scheme _ _ ty, body) =
        let dst = case smLookup g pending of
                    Just (Scheme _ _ t) -> t
                    Nothing -> ty
            (actual, s1) = checkAction tbl pending [] False body s
        in requireFlow (eLoc body) actual dst s1
      RowState n _ = start
      RowState _ cs = foldl check start defs
      edges = reverse cs
      sub = if n == 0 then [] else restrictInputs edges
      apply (Inclusion loc a b) = Inclusion loc (substTy sub a) (substTy sub b)
      bounds = solveRows (if null sub then edges else map apply edges)
      store rows (g, _, _) =
        if smMember g sigs then rows
        else case smLookup g pending of
               Just (Scheme vs ctx t) ->
                 let ty = freezeRows bounds (substTy sub t)
                 in smInsert g (Scheme (nubStr (vs ++ rowVariables ty)) ctx ty) rows
               Nothing -> rows
  in foldl store sigs defs

checkContract :: SLoc -> Ty -> Ty -> ()
checkContract loc actual declared =
  let RowState _ cs = requireFlow loc actual declared (RowState 0 [])
      _ = solveRows cs
  in ()

checkActionExports :: Tables -> EffectSigs -> [(SLoc, Str, Str, Ty)] -> ()
checkActionExports tbl sigs exports =
  let check _ (loc, _, g, declared) =
        let sig = case smLookup g sigs of
                    Just sc -> Just sc
                    Nothing -> lookupSig tbl g
        in case sig of
             Just (Scheme _ _ actual) | tyEq (eraseEffects actual) (eraseEffects declared) ->
               checkContract loc actual declared
             _ -> dieLoc loc "foreign export type mismatch"
  in foldl check () exports
