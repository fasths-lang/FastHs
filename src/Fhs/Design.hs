module Fhs.Design (emitDesign) where

import Fhs.Infer
import Fhs.Rename
import Fhs.Repl (prettyScheme, prettyTyPrec, buildVarRenameFor, displaySig)
import Fhs.StrMap
import Fhs.Syntax
import Fhs.Types
import Fhs.Util

-- Private JSON lines preserve local bindings and resolved globals before specialization.
quoted :: Str -> Str
quoted s =
  let hex i = strAt "0123456789abcdef" i
      encode c =
        let n = ord c
        in if c == '"' || c == '\\' then ['\\', c]
           else if n < 32 then ['\\', 'u', '0', '0', hex (n `quot` 16), hex (n `rem` 16)]
           else [c]
  in strConcat ["\"", strFromChars (concatMap encode (strToChars s)), "\""]

array :: [Str] -> Str
array xs = strConcat ["[", strJoin "," xs, "]"]

record :: Str -> SLoc -> [Str] -> Str
record kind (SLoc _ l c) xs = array (quoted kind : showInt l : showInt c : xs)

binding :: Decl -> Str
binding (DEqn l name [] (Rhs _ [GuardedRhs _ [] e] [])) =
  record "bind" l [quoted name, expression e]
binding (DPatBind l (PVar _ name) (Rhs _ [GuardedRhs _ [] e] [])) =
  record "bind" l [quoted name, expression e]
binding _ = "null"

expression :: Expr -> Str
expression e =
  let row = record "unknown" (exprLoc e)
      spine (EApp _ f a) args = spine f (expression a : args)
      spine (EParen _ a) args = spine a args
      spine f args = record "call" (exprLoc e) [expression f, array args]
  in case e of
    EApp _ _ _ -> spine e []
    EVar l q -> record "var" l [quoted (showQName q)]
    ECon l q -> record "constructor" l [quoted (showQName q)]
    EParen _ x -> expression x
    ESig _ x _ -> expression x
    ELet l ds body -> record "let" l [array (map binding ds), expression body]
    EInt l i -> record "literal" l [quoted "number", quoted (showInt i)]
    EBigInt l s -> record "literal" l [quoted "number", quoted s]
    EFloat l s -> record "literal" l [quoted "float", quoted s]
    EChar l n -> record "literal" l [quoted "char", quoted (showInt n)]
    EStr l s -> record "literal" l [quoted "string", quoted s]
    EIf _ _ _ _ -> row [quoted "branch"]
    ECase _ _ _ -> row [quoted "case"]
    EDo _ _ -> row [quoted "do"]
    ELam _ _ _ -> row [quoted "lambda"]
    _ -> row [quoted "unsupported expression"]

-- Derive ports from the type tree. Parenthesized functions stay one input.
ports :: Ty -> ([Ty], Ty)
ports (TFun x xs) = let (args, r) = ports xs in (x : args, r)
ports t = ([], t)

signature :: CoreProg -> StrMap Str -> Str -> Str
signature cp surface name =
  case cpEffectSig cp name of
    Nothing -> "null"
    Just sc@(Scheme vs ctx ty) ->
      let (args, r) = ports ty
          vm = buildVarRenameFor ctx ty (nubStr (freeTyVarsTy ty ++ vs ++ concatMap freeTyVarsPred ctx))
          pretty t = quoted (prettyTyPrec vm 0 t)
          first (TFun _ _) = False
          first (TCon _ ts) = all first ts
          first _ = False
          simple = null vs && null ctx && all first (r : args) && not (smMember name surface)
      in array [quoted (prettyScheme sc), array (map pretty args), pretty r,
                if simple then "true" else "false", quoted (displaySig surface name sc)]

declaration :: CoreProg -> StrMap Str -> Decl -> [Str]
declaration cp surface d =
  let parameter (PVar _ v) = quoted v
      parameter _ = "null"
      body (Rhs _ [GuardedRhs _ [] x] []) = expression x
      body (Rhs l _ _) = record "unknown" l [quoted "guard or where"]
      sig = signature cp surface
  in case d of
    DSig l names _ _ -> map (\n -> record "sig" l [quoted n, sig n]) names
    DEqn l n ps rhs -> [record "def" l [quoted n, sig n, array (map parameter ps), body rhs]]
    DData l _ n vs cs _ -> [record "data" l [quoted n, showInt (length vs), showInt (length cs)]]
    DNewtype l _ n vs _ _ -> [record "newtype" l [quoted n, showInt (length vs), "1"]]
    DForeignImport l _ _ n _ -> [record "foreign" l [quoted n, sig n]]
    _ -> [array [quoted "other"]]

emitDesign :: Str -> Str -> [Module] -> StrMap ModExports -> StrMap Str -> CoreProg -> IO ()
emitDesign prefix root mods exports surface cp = do
  let names t = array (map (quoted . snd) (smToList t))
      imported (ImportDecl _ _ m _ _) = quoted m
      emit (Module (SLoc file _ _) m _ imps ds) =
        if strStartsWith prefix file && not (strEq m root) then return ()
        else case smLookup m exports of
          Nothing -> die (strAppend "missing exports: " m)
          Just ex -> putStrLn (array [quoted m, quoted file, array (map imported imps),
            names (meVals ex), names (meTypes ex), names (meCons ex),
            array (concatMap (declaration cp surface) ds)])
  putStrLn (array [quoted "fhs-design/1", quoted root, showInt (smSize (cpGlobals cp))])
  mapM_ emit mods
