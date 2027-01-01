"""Exercise the type checker alone, before specialization or MIR can reject a program.

All snippets are unreachable from main. Matching the expected diagnostic keeps
parse errors, resolution failures and backend restrictions from hiding a leak.
"""

import os
from pathlib import Path
import subprocess
import tempfile


ROOT = Path(os.environ.get("FASTHS_DIR", Path(__file__).resolve().parents[1])).resolve()
FHS = Path(os.environ.get("FHS", ROOT / "bin" / ("fhs.exe" if os.name == "nt" else "fhs"))).resolve()

ACTION = """class Action m where
  run :: Int -> m ()
instance Action IO where
  run = printInt
"""

# Put each action in a context that has enough authority, then omit it.
# The index is a test name, not an identifier used by the source program.
ACTIONS = {
    "constant_branch": "if False then printInt 1 else return ()",
    "unreachable_case": "case Just 1 of { Just _ -> return (); Nothing -> printInt 1 }",
    "continuation": "return 1 >>= printInt",
    "discarded_callback": "when False (printInt 1)",
    "handler": r"catchIOError (return ()) (\_ -> printInt 1)",
    "region": "withRegion 4096 (printInt 1)",
    "nested_bind": "do { a <- return (printInt 1); a }",
    "nested_maybe": "case Just (printInt 1) of { Just a -> a; Nothing -> return () }",
    "nested_tuple": "fst (printInt 1, ())",
    "visible_application": "id @(Effect [Console] ()) (printInt 1)",
    "local_poly": "let { f :: Effect e a -> Effect e a; f x = x } in f (printInt 1)",
}

# A user class can introduce arbitrary IO. An unconstrained row cannot
# certify its implementation, even through helpers and local generalization.
CUSTOM = {
    "method": ("", "run 1"),
    "inferred_helper": ("other x = run x", "other 1"),
    "declared_helper": ("other :: Action m => Int -> m ()\nother = run", "other 1"),
    "local_helper": ("", "let helper x = run x in helper 1"),
    "local_signature": ("", "let { helper :: Action m => Int -> m (); helper = run } in helper 1"),
    "argument": ("invoke :: (Int -> Effect e ()) -> Effect e ()\ninvoke f = f 1", "invoke run"),
}

# Distinct parameter/result variance, aliases, recursion and nested actions.
REJECT = {
    "top_vs_known_labels": """type Alias = IO ()
opaque :: Alias
opaque = return ()
bad :: Effect [Console,FileSystem,Network,Clock,Random,Process,Environment,Foreign,State] ()
bad = opaque""",
    "top_vs_tail": "bad :: IO a -> Effect [Console, e] a\nbad x = x",
    "action_annotation": "bad :: Effect [] ()\nbad = id (return () :: IO ())",
    "function_annotation": "bad :: Effect [Console] ()\nbad = id (printInt :: Int -> IO ()) 1",
    "tail_alias": "bad :: Effect e () -> Effect f ()\nbad x = x",
    "tail_cannot_subtract": "bad :: Effect [Console, e] a -> Effect e a\nbad x = x",
    "tail_cannot_hide": "bad :: Effect e ()\nbad = printInt 1",
    "nested_result": "bad :: Effect [] (Effect [] ())\nbad = return (printInt 1)",
    "nested_maybe_result": "bad :: Maybe (Effect [] ())\nbad = Just (printInt 1)",
    "nested_constructor": """data Box a = Box a
bad :: Effect [] ()
bad = case Box (printInt 1) of { Box a -> a }""",
    "newtype_io": """newtype Box = Box (IO ())
bad :: Effect [] ()
bad = case Box (printInt 1) of { Box a -> a }""",
    "effect_field": """newtype Box = Box (Effect [Console] ())
bad :: Box
bad = Box (return () :: IO ())""",
    "dead_local": """outer :: IO ()
outer = do
  let bad :: Effect [] ()
      bad = printInt 1
  return ()""",
    "local_annotation": """bad :: Effect [] ()
bad = let { a :: IO (); a = return () } in a""",
    "callback_variance": """narrow :: (Int -> Effect [Console] ()) -> Effect [Console] ()
narrow f = f 1
bad :: (Int -> IO ()) -> Effect [Console] ()
bad = narrow""",
    "double_variance": """sink :: (Effect [Console] () -> Int) -> Int
sink f = f (printInt 1)
bad :: (Effect [] () -> Int) -> Int
bad = sink""",
    "mutable_invariance": """bad :: Ref (Effect [Console] ()) -> Ref (Effect [Clock, Console] ())
bad = id""",
    "ref_read": """bad :: Ref (IO ()) -> Effect [State] ()
bad ref = do { a <- readRef ref; a }""",
    "ref_write": """bad :: Ref (Effect [] ()) -> Effect [State] ()
bad ref = writeRef ref (printInt 1)""",
    "unsigned_scc": """first x = if x <= 1 then printInt x else second (x - 1)
second x = first x
bad :: Effect [] ()
bad = second 3""",
}

# World is an implementation token. Capturing it in a function would
# turn a delayed pure callback into a way to run an undeclared effect.
WORLD = {
    "construct": "type Alias = World\nbad :: Alias\nbad = World",
    "unIO": "bad :: Int\nbad = unIO readInt World",
    "raw": "bad :: World -> Int\nbad w = id primReadInt w",
    "return_token": r"bad = IO (\w -> w)",
    "return_token_ref": r"bad = IO (\w -> primNewRef w w)",
    "capture": r"bad = IO (\w -> \n -> primPrintInt n w)",
    "capture_unIO": r"bad = IO (\w -> \_ -> unIO readInt w)",
    "capture_local": r"bad = IO (\w -> let f n = primPrintInt n w in f)",
    "capture_alias": r"bad = IO (\w -> let p = primPrintInt in \n -> p n w)",
    "flip_unIO": r"bad = IO (\w -> flip unIO w)",
    "flip_print": r"bad = IO (\w -> flip primPrintInt w)",
    "token_field": r"""data Holder = Holder World
bad = IO (\w -> Holder w)""",
    "abstract_worker": r"""apply :: (Int -> s -> ()) -> s -> Int -> ()
apply f x n = f n x
bad = IO (\w -> apply primPrintInt w)""",
    "capture_wrapper": r"""newtype Callback = C (Int -> ())
bad = IO (\w -> C (\n -> primPrintInt n w))""",
}


def main():
    errors = []
    positive = negative = 0
    env = dict(os.environ, FASTHS_DIR=str(ROOT))
    with tempfile.TemporaryDirectory(prefix="fhs-row-check-") as directory:
        path = Path(directory, "Main.hs")

        def check(label, body, error=None):
            nonlocal positive, negative
            path.write_text("module Main where\n" + body + "\nmain :: IO ()\nmain = return ()\n",
                            encoding="utf-8")
            result = subprocess.run([FHS, "--repl-check", path.name], env=env, cwd=directory,
                                    text=True, capture_output=True, timeout=45)
            if error is None:
                positive += 1
                ok = result.returncode == 0
            else:
                negative += 1
                ok = (result.returncode == 1 and error in result.stderr
                      and "internal error" not in result.stderr)
            if not ok:
                errors.append(f"{label} expected {error!r}, got {result.returncode}\n{body}\n{result.stderr}")

        for label, action in ACTIONS.items():
            check(label, "f :: Effect [Console] ()\nf = " + action)
            check(label, "f :: Effect [] ()\nf = " + action, "effect mismatch")
        for label, (helper, action) in CUSTOM.items():
            prefix = ACTION + helper + "\n"
            check(label, prefix + "f :: IO ()\nf = " + action)
            check(label, prefix + "f :: Effect [] ()\nf = " + action, "effect mismatch")
        for label, body in REJECT.items():
            check(label, body, "effect mismatch")
        for label, body in WORLD.items():
            check(label, body, "World")

        forward = """wide :: (Int -> Effect [Console,Clock] ()) -> Effect [Clock,Console] ()
wide f = f 1
narrow :: (Int -> Effect [Console,FileSystem] ()) -> Effect [FileSystem,Console] ()
narrow f = f 2
forward f = wide f >> narrow f
caller :: Effect [Console,Clock,FileSystem] ()
"""
        check("inferred_upper", forward + "caller = forward printInt")
        check("inferred_upper_violation", forward + 'caller = forward (\\_ -> fileExists "x" >> return ())',
              "effect mismatch")
        check("inferred_upper_opaque", forward + "caller = forward (printInt :: Int -> IO ())",
              "effect mismatch")
        check("local_lambda_independent", """caller :: Effect [Console,FileSystem] ()
caller = do
  let f task = task >> printInt 0
  _ <- (f (return ()) :: Effect [Console] ())
  f (fileExists "x")""")
        check("captured_action", """caller :: IO () -> Effect [Console] ()
caller outer = let f task = task >> outer in f (printInt 1)""", "effect mismatch")
        check("captured_ref", """caller :: Ref (IO ()) -> Effect [State] ()
caller ref = do
  let f task = do { task; a <- readRef ref; a }
  f (return ())""", "effect mismatch")
        check("local_restricted", """onlyConsole :: Effect [Console] () -> Effect [Console] ()
onlyConsole task = task
caller :: Effect [Console, FileSystem] ()
caller = let f t = onlyConsole t in f (fileExists "x" >> return ())""", "effect mismatch")
        # A naive checker recursively clones the previous binding's entire
        # constraint graph twice at each level. No code generation is needed.
        nested = ["  let f0 t = t >> printInt 0"]
        nested += [f"      f{i} t = f{i-1} (f{i-1} t)" for i in range(1, 28)]
        chain = "many = do\n" + "\n".join(nested) + "\n  f27 (fileExists \"x\" >> return ())"
        check("nested_lambdas", "many :: Effect [FileSystem,Console] ()\n" + chain)
        check("nested_omission", "many :: Effect [Console] ()\n" + chain, "effect mismatch")
        check("nominal_action", """newtype C = C (Effect [Console] ())
unwrap :: C -> Effect [Console] ()
unwrap (C x) = x
f :: Effect [Console] ()
f = unwrap (C (printInt 1))""")
        check("legacy_action", r"""f :: IO Int
f = IO (\w -> primReadInt w)""")
        check("empty_action_is_an_action",
              "bad :: Int\nbad = (return 1 :: Effect [] Int)", "type inference failed")
        check("case_IO", "bad :: IO Int -> Int\nbad (IO _) = 0", "cannot be deconstructed")
        check("fake_primitive", 'bad :: Int -> Effect [] ()\nbad = _primitive "fast.printInt"',
              "primitive 'fast.printInt'")
        check("pure_ffi", 'foreign import ccall "host" bad :: Int -> Int', "foreign import requires")
        check("wrong_ffi_row", 'foreign import ccall "host" bad :: Int -> Effect [Console] ()',
              "foreign import requires")
        check("nested_primitive", """class Host a where
  doIt :: a -> IO ()
instance Host Int where
  doIt = _primitive "fast.printInt" """, "primitive 'fast.printInt'")
        check("alias_narrowing", """echo :: Int -> IO Int
echo x = do { printInt x; return x }
foreign export ccall "echo" echo :: Int -> IO Int
foreign import ccall "echo" bad :: Int -> Effect [Foreign] Int""", "effect mismatch")
        check("export_narrowing", """echo :: Int -> IO Int
echo x = return x
foreign export ccall "echo" echo :: Int -> Effect [Foreign] Int""", "effect mismatch")
        check("export_widening", """echo :: Int -> Effect [Console] Int
echo x = do { printInt x; return x }
foreign export ccall "echo" echo :: Int -> Effect [Console] Int
foreign import ccall "echo" call :: Int -> Effect [Foreign,Console] Int""")
        opaque = """import Foreign.Ptr
echo :: Int -> IO Int
echo x = printInt x >> return x
foreign export ccall "echo" echo :: Int -> IO Int
"""
        addr = 'foreign import ccall "&echo" ptr :: FunPtr (Int -> IO Int)\n'
        dyn = 'foreign import ccall "dynamic" invoke :: FunPtr (Int -> IO Int) -> Int -> Effect [Foreign] Int\n'
        check("dynamic_io", opaque + addr + dyn + "bad = invoke ptr 1", "effect mismatch")
        check("dynamic_cast", opaque + addr + dyn.replace("IO Int", "Int")
              + "bad = invoke (castFunPtr ptr) 1", "effect mismatch")
        check("dynamic_opaque", opaque + addr + dyn.replace("Effect [Foreign]", "IO")
              + "ok = invoke ptr 1")
        check("dynamic_callback", "import Foreign.Ptr\n" + dyn, "effect mismatch")
        check("dynamic_abi", "import Foreign.Ptr\n" + dyn.replace("Int -> IO Int", "Char -> Int"),
              "conflicting foreign signatures")
        check("dynamic_ptr", "import Foreign.Ptr\n" + dyn.replace("FunPtr", "Ptr"),
              "dynamic requires FunPtr")
        check("address_io", opaque + addr.replace("IO Int", "Effect [Foreign] Int"), "effect mismatch")
        check("address_data", opaque + addr.replace("FunPtr (Int -> IO Int)", "Ptr Int"),
              "requires a matching FunPtr")
        check("address_scalar", 'foreign import ccall "&foo" ptr :: Int', "foreign import requires")
        check("indexed_data", "data C e = C (Effect e ())", "row parameters on data")
        check("indexed_class", "class C e where\n  run :: Effect e ()", "row parameters on classes")
        check("effect_constraint", """class C a where
  run :: a -> Int
bad :: C (Effect [] ()) => Int
bad = 1""", "Effect cannot determine a class constraint")

        # Issue #25: Row predicates (Subset, Lacks, Has), rigid assumptions,
        # contradictions, ambiguity, local generalization, recursive groups,
        # Ref invariance, and imported callbacks.
        pred_defs = """import qualified System.Time as T
import qualified Network.Socket as S
runStep :: Subset e [Clock, State] => Effect e a -> Effect e a
runStep action = action
withoutNetwork :: Lacks Network e => Effect e a -> Effect e a
withoutNetwork action = action
logThen :: Has Console e => Effect e a -> Effect e a
logThen action = putStrLn "start" >> action
"""
        check("pred_examples_ok", pred_defs + """okEmpty :: Effect [] Int
okEmpty = runStep (return 1)
okClock :: Effect [Clock] Int
okClock = runStep T.getTime
okNoNet :: Effect [Clock, Console] ()
okNoNet = withoutNetwork (logThen (T.getTime >> return ()))
okSubEntailsLacks :: Subset e [Clock, State] => Effect e a -> Effect e a
okSubEntailsLacks x = withoutNetwork x
okSubInter :: (Subset e [Clock, Console], Subset e [Clock, State]) => Effect e a -> Effect e a
okSubInter x = let onlyClock :: Subset r [Clock] => Effect r b -> Effect r b; onlyClock y = y in onlyClock x
okSubExclNarrow :: (Subset e [Clock, Network], Lacks Network e) => Effect e a -> Effect e a
okSubExclNarrow x = let onlyClock :: Subset r [Clock] => Effect r b -> Effect r b; onlyClock y = y in onlyClock x
okTrans :: (Subset e f, Subset f [Clock, State], Has Clock e) => Effect e a -> Effect f a
okTrans x = runStep (T.getTime >> x)
okHasAndSub :: (Subset e [Clock, State], Has Clock e) => Effect e a -> Effect e a
okHasAndSub x = T.getTime >> x""")
        check("pred_network_fails_subset", pred_defs + """bad :: Effect [Network] ()
bad = runStep (S.tcpConnect "127.0.0.1" 80 >> return ())""", "effect mismatch")
        check("pred_network_fails_lacks", pred_defs + """bad :: Effect [Network] ()
bad = withoutNetwork (S.tcpConnect "127.0.0.1" 80 >> return ())""", "effect mismatch")
        check("pred_upper_alone_cannot_introduce_clock", pred_defs + """bad :: Subset e [Clock, State] => Effect e a -> Effect e a
bad action = T.getTime >> action""", "effect mismatch")
        check("pred_contra_has_lacks", """bad :: (Has Network e, Lacks Network e) => Effect e a -> Effect e a
bad x = x""", "contradictory effect constraint")
        check("pred_contra_has_subset", """bad :: (Has Network e, Subset e [Clock, State]) => Effect e a -> Effect e a
bad x = x""", "contradictory effect constraint")
        check("pred_contra_closed_has", """bad :: Has Console [Clock] => Effect [Clock] ()
bad = return ()""", "contradictory effect constraint")
        check("pred_contra_closed_lacks", """bad :: Lacks Console [Console] => Effect [Console] ()
bad = return ()""", "contradictory effect constraint")
        check("pred_contra_pure_closed", """bad :: Subset [Network] [Clock, State] => Int
bad = 1""", "contradictory effect constraint")
        check("pred_missing_rigid_subset", pred_defs + """bad :: Effect e a -> Effect e a
bad x = runStep x""", "effect mismatch")
        check("pred_missing_rigid_lacks", pred_defs + """bad :: Effect e a -> Effect e a
bad x = withoutNetwork x""", "effect mismatch")
        check("pred_missing_rigid_has", pred_defs + """bad :: Effect e a -> Effect e a
bad x = logThen x""", "effect mismatch")
        check("pred_opaque_io_subset", pred_defs + """opaque :: IO ()
opaque = return ()
bad :: IO ()
bad = runStep opaque""", "effect mismatch")
        check("pred_opaque_io_lacks", pred_defs + """opaque :: IO ()
opaque = return ()
bad :: IO ()
bad = withoutNetwork opaque""", "effect mismatch")
        check("pred_hidden_alias", pred_defs + """type NetTask = Effect [Network] ()
act :: NetTask
act = S.tcpConnect "127.0.0.1" 80 >> return ()
bad :: Effect [Network] ()
bad = withoutNetwork act""", "effect mismatch")
        check("pred_hidden_local", pred_defs + """bad :: Effect [Network] ()
bad = let hidden = S.tcpConnect "127.0.0.1" 80 >> return () in withoutNetwork hidden""", "effect mismatch")
        check("pred_ref_invariance_has", """needConsole :: Has Console e => Ref (Effect e ()) -> Effect [State] ()
needConsole r = writeRef r (putStrLn "x")
bad :: Ref (Effect [] ()) -> Effect [State] ()
bad r = needConsole r""", "effect mismatch")
        check("pred_ref_invariance_lacks", """noNetRef :: Lacks Network e => Ref (Effect e ()) -> Effect [State] ()
noNetRef _ = return ()
bad :: Ref (Effect [Network] ()) -> Effect [State] ()
bad r = noNetRef r""", "effect mismatch")
        check("pred_local_poly_ok", pred_defs + """ok :: Effect [Clock, State] ()
ok = do
  let f t = runStep t
  _ <- (f (return ()) :: Effect [] ())
  f (T.getTime >> return ())""")
        check("pred_local_poly_reject", pred_defs + """bad :: Effect [Network] ()
bad = let f t = runStep t in f (S.tcpConnect "127.0.0.1" 80 >> return ())""", "effect mismatch")
        check("pred_recursive_group_ok", pred_defs + """stepA :: Subset e [Clock, State] => Int -> Effect e () -> Effect e ()
stepA n x = if n <= 0 then runStep x else stepB (n - 1) x
stepB :: Subset e [Clock, State] => Int -> Effect e () -> Effect e ()
stepB n x = if n <= 0 then runStep x else stepA (n - 1) x
ok :: Effect [Clock] ()
ok = stepA 2 (T.getTime >> return ())""")
        check("pred_recursive_group_reject", pred_defs + """stepA :: Subset e [Clock, State] => Int -> Effect e () -> Effect e ()
stepA n x = if n <= 0 then runStep x else stepB (n - 1) x
stepB :: Subset e [Clock, State] => Int -> Effect e () -> Effect e ()
stepB n x = if n <= 0 then runStep x else stepA (n - 1) x
bad :: Effect [Network] ()
bad = stepA 2 (S.tcpConnect "127.0.0.1" 80 >> return ())""", "effect mismatch")
        check("pred_ambiguous_var", """bad :: Subset e [Clock] => Int -> Int
bad x = x""", "ambiguous constraint variable")
        check("pred_local_ambiguous_var", """bad :: Int
bad = let { g :: Has Console e => Int; g = 1 } in g""", "ambiguous constraint variable")
        check("pred_kind_mismatch", """bad :: Subset e [Clock] => e -> ()
bad _ = ()""", "kind mismatch")

        # Issue #27: Named capability sets / row aliases, composition,
        # cross-module policies, ordinary list preservation, and definition-site errors.
        Path(directory, "PolicyLib.hs").write_text("""module PolicyLib (ComputeAllowed, PureOnly, WithConsole, runPolicy, applyHelper) where
type PureOnly :: Row = []
type ComputeAllowed :: Row = [Clock, State]
type WithConsole e :: Row = [Console, e]
runPolicy :: Subset e ComputeAllowed => Effect e a -> Effect e a
runPolicy x = x
applyHelper :: (a -> Effect e b) -> a -> Effect e b
applyHelper f x = f x
""", encoding="utf-8")
        check("policy_imported_ok", """import PolicyLib
import qualified System.Time as T
import System.Clock (Clock, realClock)
type Clocks = [Clock]
type Composed :: Row = [Console, ComputeAllowed]
clocks :: Clocks
clocks = [realClock]
subTight :: Subset e [Clock] => Effect e a -> Effect e a
subTight x = runPolicy x
okEmpty :: Effect PureOnly Int
okEmpty = runPolicy (return (length clocks))
okSub :: Effect [Clock] Int
okSub = subTight T.getTime
okComposed :: Effect Composed ()
okComposed = putStrLn "ok" >> (T.getTime >> return ())
okParam :: Effect (WithConsole ComputeAllowed) ()
okParam = putStrLn "ok" >> (T.getTime >> return ())""")
        check("policy_imported_callback_reject", """import PolicyLib
import qualified Network.Socket as S
bad :: Effect [Network] ()
bad = runPolicy (applyHelper (\\_ -> S.tcpConnect "127.0.0.1" 80 >> return ()) ())""", "ComputeAllowed")
        check("policy_unconstrained_tail_reject", """import PolicyLib
bad :: Effect e a -> Effect e a
bad x = runPolicy x""", "ComputeAllowed")
        check("policy_cycle_at_def", """type CycA :: Row = CycB
type CycB :: Row = CycA""", "recursive type synonym")
        check("policy_bad_kind_at_def", """type BadPol :: Row = Int""", "kind mismatch")
        check("policy_unknown_label_at_def", """type BadPol :: Row = [UnknownLabel]""", "unknown effect label")
    if errors:
        raise AssertionError("\n".join(errors))
    print(f"Effect isolation passed {positive} positive and {negative} negative front-end checks.")


if __name__ == "__main__":
    main()
