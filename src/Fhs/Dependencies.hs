module Fhs.Dependencies where
import Fhs.Util
import Fhs.Syntax

-- Global names for SCC ordering and tuple constructors used by a program.
collectDeclsDeps :: [Decl] -> [Str]
collectDeclsDeps ds =
  let go []     acc = nubStr (reverse acc)
      go (d:rs) acc = go rs (collectDeclDeps d acc)
  in go ds []

collectDeclDeps :: Decl -> [Str] -> [Str]
collectDeclDeps d acc =
  case d of
    DEqn _ _ ps rhs -> collectRhsDeps rhs (foldl (\a p -> collectPatDeps p a) acc ps)
    DPatBind _ p rhs -> collectRhsDeps rhs (collectPatDeps p acc)
    DData _ _ _ _ cs _ -> foldl (\a c -> foldr collectTypeDeps a (conDeclTypes c)) acc cs
    DNewtype _ _ _ _ c _ -> foldr collectTypeDeps acc (conDeclTypes c)
    DType _ _ _ ty -> collectTypeDeps ty acc
    DSig _ _ ctx ty -> collectTypeDeps ty (foldr (\(PConstraint _ _ ts) a -> foldr collectTypeDeps a ts) acc ctx)
    DClass _ ctx _ _ _ ds -> foldr collectDeclDeps (foldr (\(PConstraint _ _ ts) a -> foldr collectTypeDeps a ts) acc ctx) ds
    DInstance _ ctx _ tys ds ->
      let acc1 = foldr collectTypeDeps acc tys
          acc2 = foldr (\(PConstraint _ _ ts) a -> foldr collectTypeDeps a ts) acc1 ctx
      in foldr collectDeclDeps acc2 ds
    _ -> acc

collectTypeDeps :: PType -> [Str] -> [Str]
collectTypeDeps (PTVar _ _) acc = acc
collectTypeDeps (PTCon _ q) acc = showQName q : acc
collectTypeDeps (PTApp _ a b) acc = collectTypeDeps a (collectTypeDeps b acc)
collectTypeDeps (PTFun _ a b) acc = collectTypeDeps a (collectTypeDeps b acc)
collectTypeDeps (PTList _ t) acc = collectTypeDeps t acc
collectTypeDeps (PTTuple _ ts) acc = tupleConName (length ts) : foldr collectTypeDeps acc ts
collectTypeDeps (PTWild _) acc = acc
collectTypeDeps (PTForall _ _ ctx t) acc =
  collectTypeDeps t (foldr (\(PConstraint _ _ ts) a -> foldr collectTypeDeps a ts) acc ctx)

collectPatDeps :: Pat -> [Str] -> [Str]
collectPatDeps pat acc =
  case pat of
    PInt _ _            -> "FastPrelude.fromInteger" : "FastPrelude.fromInt" : "FastPrelude.==" : acc
    PBigInt _ _         -> "FastPrelude.fromInteger" : "FastPrelude.integerFromStr" : "FastPrelude.==" : acc
    PFloat _ _          -> "FastPrelude.fromDecimal" : "FastPrelude.==" : acc
    PChar _ _           -> "FastPrelude.==" : acc
    PStr _ _            -> "FastPrelude.fromStrLit" : "FastPrelude.==" : acc
    PCon _ q ps         -> showQName q : foldl (\a p -> collectPatDeps p a) acc ps
    PRec _ q fs _       -> showQName q : foldl (\a (_, _, p) -> collectPatDeps p a) acc fs
    PInfix _ l _ r      -> collectPatDeps r (collectPatDeps l acc)
    PAs _ _ p           -> collectPatDeps p acc
    PTuple _ ps         -> tupleConName (length ps) : foldl (\a p -> collectPatDeps p a) acc ps
    PList _ ps          -> foldl (\a p -> collectPatDeps p a) acc ps
    PParen _ p          -> collectPatDeps p acc
    PSig _ p t          -> collectTypeDeps t (collectPatDeps p acc)
    _                   -> acc

collectStmtsDeps :: [Stmt] -> [Str] -> [Str]
collectStmtsDeps stmts acc =
  foldl (\a s ->
           case s of
             SBind _ p e -> collectExprDeps e (collectPatDeps p a)
             SLet _ ds   -> foldl (\x d -> collectDeclDeps d x) a ds
             SExpr _ e   -> collectExprDeps e a)
        acc stmts

collectRhsDeps :: Rhs -> [Str] -> [Str]
collectRhsDeps (Rhs _ grhss whs) acc =
  let acc1 = foldl (\a d -> collectDeclDeps d a) acc whs
  in foldl (\a (GuardedRhs _ gs body) ->
              collectExprDeps body (collectStmtsDeps gs a))
           acc1 grhss

collectExprDeps :: Expr -> [Str] -> [Str]
collectExprDeps expr acc =
  case expr of
    EVar _ q@(QName (Just _) _) -> showQName q : acc
    EVar _ _                    -> acc
    ECon _ q                    -> showQName q : acc
    EInt _ _                    -> "FastPrelude.fromInteger" : "FastPrelude.fromInt" : acc
    EBigInt _ _                 -> "FastPrelude.fromInteger" : "FastPrelude.integerFromStr" : acc
    EFloat _ _                  -> "FastPrelude.fromDecimal" : acc
    EStr _ _                    -> "FastPrelude.fromStrLit" : acc
    EApp _ f a                  -> collectExprDeps a (collectExprDeps f acc)
    ETypeApp _ f t              -> collectTypeDeps t (collectExprDeps f acc)
    ELam _ ps b                 -> collectExprDeps b (foldl (\a p -> collectPatDeps p a) acc ps)
    ELet _ ds b                 -> collectExprDeps b (foldl (\a d -> collectDeclDeps d a) acc ds)
    EIf _ c t e                 -> collectExprDeps e (collectExprDeps t (collectExprDeps c acc))
    EMultiIf _ grhss            ->
      foldl (\a (GuardedRhs _ gs b) -> collectExprDeps b (collectStmtsDeps gs a)) acc grhss
    ECase _ s alts ->
      let acc1 = collectExprDeps s acc
      in foldl (\a (Alt _ p grhss whs) ->
                  let a1 = collectPatDeps p a
                      a2 = foldl (\x d -> collectDeclDeps d x) a1 whs
                  in foldl (\x (GuardedRhs _ gs b) ->
                              collectExprDeps b (collectStmtsDeps gs x))
                           a2 grhss)
               acc1 alts
    EDo _ stmts ->
      collectStmtsDeps stmts ("FastPrelude.>>=" : "FastPrelude.>>" : acc)
    ETuple _ es             -> tupleConName (length es) : foldl (\a e -> collectExprDeps e a) acc es
    EList _ es              -> foldl (\a e -> collectExprDeps e a) acc es
    EListComp _ e quals     -> collectExprDeps e (collectStmtsDeps quals ("FastPrelude.foldl" : "FastPrelude.snoc" : acc))
    EEnumFromTo _ a b       -> collectExprDeps b (collectExprDeps a ("FastPrelude.enumFromTo" : acc))
    EEnumFromThenTo _ a b c -> collectExprDeps c (collectExprDeps b (collectExprDeps a ("FastPrelude.enumFromThenTo" : acc)))
    ENeg _ e                -> collectExprDeps e ("FastPrelude.negate" : acc)
    ESectL _ e q@(QName (Just _) _) -> collectExprDeps e (showQName q : acc)
    ESectL _ e _            -> collectExprDeps e acc
    ESectR _ q@(QName (Just _) _) e -> collectExprDeps e (showQName q : acc)
    ESectR _ _ e            -> collectExprDeps e acc
    ESig _ e t              -> collectTypeDeps t (collectExprDeps e acc)
    EParen _ e              -> collectExprDeps e acc
    ERecCon _ q fs _        -> showQName q : foldl (\a (_, _, e) -> collectExprDeps e a) acc fs
    ERecUpd _ e fs          -> collectExprDeps e (foldl (\a (_, _, v) -> collectExprDeps v a) acc fs)
    _                       -> acc
