-- Independently exercise the real parser, renamer, inference and specializer.
-- The inventory run disables lazy library inference, including for private bodies.
module SourceInventory where
import Fhs.Util
import Fhs.Loader
import Fhs.CPP
import Fhs.Syntax
import Fhs.Types
import Fhs.EffectPrim (adapterSymbolMask)
import Fhs.StrMap
import Fhs.Rename
import Fhs.Desugar
import Fhs.Infer
import Fhs.Dependent (prepareDependent)
import Fhs.Spec
import Fhs.MirOpt (mirPassNames)

inventory :: [Module] -> Tables -> IO ()
inventory renamed tbl = do
  let cp = inferGlobals "lib/" (\_ _ -> False) tbl
      report m nm =
        let kind = if smMember nm (cpGlobals cp) then "core" else if smMember nm (tblPrims tbl) then "prim" else "missing"
        in putStrLn (strJoin "\t" [kind, m, nm])
      decl m (DEqn _ nm _ _) = report m nm
      decl m (DForeignImport (SLoc _ line _) _ symbol nm _) = do
        report m nm
        let mode = case lookupSig tbl nm of
              Just (Scheme _ _ ty) -> case snd (tyArrows ty) of
                TCon "FastPrelude.IO" [_] -> "IO"
                _ -> case ty of
                  TCon "Foreign.Ptr.FunPtr" [_] -> "function-address"
                  _ -> "non-IO"
              _ -> "missing"
        putStrLn (strJoin "\t" ["ffi", m, nm, symbol, showInt line, mode, showInt (adapterSymbolMask symbol)])
      decl _ _ = return ()
      visit (Module _ m _ _ ds) = do
        putStrLn (strAppend "module\t" m)
        mapM_ (decl m) ds
  putStrLn (strJoin "\t" ("passes" : mirPassNames))
  mapM_ visit renamed

-- A name absent before specEntry but present afterwards was demanded by
-- specialization. This includes wrappers inlined before LLVM emission.
demanded :: Str -> Str -> Tables -> IO ()
demanded prefix root tbl = do
  let cp = inferGlobals "lib/" (\_ (SLoc file _ _) -> strStartsWith prefix file) tbl
      initial = SpecState (cp,True) [] smEmpty [] emptyMemo smEmpty [] 0 0 (-1)
      (_, st) = specEntry (qualName root "main") initial
      (_, final) = specExports (tblForeignExports tbl) st
      fresh name = not (smMember name (cpGlobals cp))
  mapM_ putStrLn (filter fresh (smKeys (cpGlobals (spCore final))))

run :: Str -> Str -> Str -> IO ()
run mode platform target = do
  let defs = case platform of
        "windows" -> [("mingw32_HOST_OS","1"),("_WIN32","1")]
        "darwin" -> [("darwin_HOST_OS","1"),("__APPLE__","1")]
        _ -> [("linux_HOST_OS","1"),("__linux__","1")]
      dirs = if strEq mode "lib/" then ["tests/ok"] else ["src"]
  (root, mods, _) <- loadProgram False (initCppDefs defs) dirs "." target Uncached
  -- The driver consumes these two markers before renaming. Neither one
  -- declares a symbol. Keep every binding in the independent inventory.
  let binding (DLegacyIO _) = False
      binding (DBudget _ _ _) = False
      binding _ = True
      strip (Module l m es is ds) = Module l m es is (filter binding ds)
      (renamed,_) = prepareDependent "lib/" (renameProgram (map strip mods))
      tbl = buildTables renamed
  if strEq mode "inventory" then inventory renamed tbl
  else demanded mode root tbl

main :: IO ()
-- The probe typechecks the library in one region, including transitive
-- imports and all instances. The backend modules push the combined probe
-- past 2000 MiB. This 3 GiB region belongs only to the audit executable.
-- source_evidence reads this pool size for the matching native allocation.
main = withRegion 3221225472 $ do
  args <- getArgs
  case args of
    [mode, platform, path] -> run mode platform path
    _ -> die "expected mode, platform and Haskell source"
