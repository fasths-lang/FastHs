"""Dependent types. Small calculus laws, compiled decisions and erased representations.

The arithmetic laws concern unbounded integers. The finite acceptance
matrix separately exercises the actual parser, renamer and checker. The
machine contracts below use the emitted functions, including the tag and
payload of Maybe. None of these checks asserts whole-language soundness.
"""
import os
from pathlib import Path
import re
import subprocess
import tempfile

import z3

from compiler_bridge import FHS, ROOT, compile_ir
from ir_safety import parse_module, verify_ir_safety
from proof import require
from symexec import SymbolicExecutor
from verify_static import run_static
from verify_index_extensions import run_extensions
import verify_indexed_views
import verify_dependent_kernels
import verify_recursive_indices
import verify_shape_evidence
import verify_advanced_indices
import verify_zip


def kernel(ledger):
    x, y, k, n, m, i, j = z3.Ints("ix_x ix_y ix_k ix_n ix_m ix_i ix_j")
    valid = ledger.prove_valid
    valid("Fhs.Dependent", "index_unit_pivots",
          z3.And((x + y == 0) == (x == -y), (-x + y == 0) == (x == y)),
          logic="QF_LIA", detail="Exact signed unit pivots as used by assume and equalIndex.")
    valid("Fhs.Dependent", "index_composed_substitution",
          z3.Implies(x == y + k, i*x + j == i*y + i*k + j), logic="QF_NIA",
          detail="Eliminating a variable in a previous affine right-hand side.")
    valid("Fhs.Dependent", "index_positive_contradiction",
          z3.Implies(z3.And(n >= 0, k >= 0, m > 0), n*k + m > 0),
          kind="inductive", logic="QF_NIA",
          detail="Positive constant base and one nonnegative coefficient term. "
                 "A sum satisfying strictlyPositive cannot equal zero.")
    valid("Fhs.Dependent", "index_append_step",
          z3.Implies(z3.And(m == k+1, k >= 0, n >= 0),
                     z3.And(m != 0, k+n+1 == m+n)), logic="QF_LIA",
          kind="inductive", detail="Cons case and exclusion of Nil for a successor.")
    valid("Fhs.Dependent", "index_guarded_fin_transport",
          z3.Implies(z3.And(i >= 0, i < n, n == m), z3.And(i >= 0, i < m)),
          logic="QF_LIA", detail="Transport Fin along the successful Size comparison only.")
    ledger.prove_sat("Fhs.Dependent", "index_unguarded_transport_mutant",
                     z3.And(n >= 0, m >= 0, i >= 0, i < n, i >= m), logic="QF_LIA",
                     detail="Counterexample if the comparison evidence leaks to the false branch.")


def compile_case(tmp, text, *flags):
    (tmp / "Main.hs").write_text("module Main where\n" + text +
                                  "\nmain :: IO ()\nmain = return ()\n")
    proc = subprocess.run([FHS, *flags, "Main.hs"], env=dict(os.environ, FASTHS_DIR=str(ROOT)),
                          cwd=tmp, text=True, capture_output=True, timeout=40)
    require(proc.returncode in (0, 1), f"dependent probe crashed: {proc.stderr}")
    return proc


def decisions(ledger, tmp):
    # Universal polynomial equality on Nat. The small inputs are coefficients,
    # not samples of the universally quantified index n.
    observations = []
    source = """data Family (n :: Nat) where
  Base :: Family 0
  Step :: Family k -> Family (k+1)
f :: forall (n :: Nat). Family ({left}) -> Family ({right})
f x = x
"""
    for ca in range(1, 4):
        for cb in range(1, 4):
            for da in range(2):
                for db in range(2):
                    text = source.format(left=f"{ca} * n + {da}", right=f"{db} + n * {cb}")
                    result = compile_case(tmp, text, "--repl-check")
                    require(not result.returncode or "dependent index mismatch" in result.stderr,
                            result.stderr)
                    observations.append(result.returncode == 0)
    key = z3.BitVec("affine_input", 8)
    left, right = z3.UDiv(key, 12), z3.URem(z3.UDiv(key, 4), 3)
    oracle = z3.And(left == right, z3.Extract(1, 1, key) == z3.Extract(0, 0, key))
    actual = z3.Or(*[key == i for i, yes in enumerate(observations) if yes])
    ledger.prove_valid("Fhs.Dependent", "index_compiled_affine_decisions",
                       z3.Implies(z3.ULT(key, len(observations)), actual == oracle), kind="bounded",
                       detail="All 36 real judgments for a*n+b and d+n*c. "
                              "Coefficient equality characterizes equality for all natural n.")
    ast = compile_case(tmp, source.format(left="n + 1", right="1 + n"), "--dump-ast")
    require(ast.returncode == 0, ast.stderr)
    signatures = re.findall(r"^  f :: .*?Family \((\w+) \+ (\w+)\).*?Family \((\w+) \+ (\w+)\)",
                            ast.stdout, re.M)
    require(len(signatures) == 1, ast.stdout)
    n = z3.Int("parsed_n")
    tokens = {"1": z3.IntVal(1), "n": n}
    a, b, c, d = [tokens[x] for x in signatures[0]]
    ledger.prove_valid("Fhs.Parser", "index_parsed_scope_and_operand_order",
                       z3.And(a == n, b == 1, c == 1, d == n), logic="QF_LIA",
                       detail="Operands extracted from the compiler's AST for two index sums.")

    (tmp / "Kinds.hs").write_text("""module Kinds where
data Counter (k :: Nat) a where
  Start :: forall a. Counter 0 a
  Next :: forall (m :: Nat) a. a -> Counter m a -> Counter (m+1) a
one :: Counter 1 Int
one = Next 42 Start
""")
    flags = [("-S", "-O0", "-o", "test.ll"), ("-S", "-O2", "-o", "test.ll"), ("--repl-check",)]
    modes = []
    for args in flags:
        for expected in range(3):
            text = f"import qualified Kinds as K\nv :: K.Counter {expected} Int\nv = id K.one\n"
            result = compile_case(tmp, text, *args)
            require(not result.returncode or "dependent index mismatch" in result.stderr,
                    result.stderr)
            modes.append(result.returncode == 0)
    actual = z3.Or(*[key == i for i, yes in enumerate(modes) if yes])
    ledger.prove_valid("Fhs.Rename", "index_qualified_family_identity",
                       z3.Implies(z3.ULT(key, len(modes)), actual == (z3.URem(key, 3) == 1)),
                       kind="bounded", detail="Qualified import through id at 0, 1 and 2 in "
                                              "the O0, O2 and REPL checking paths.")

    for file in sorted((ROOT / "tests/err").glob("dependent_*.hs")):
        source = file.read_text().split("module Main where\n", 1)[1].split("\nmain :: IO ()", 1)[0]
        for args in flags:
            result = compile_case(tmp, source, *args)
            require(result.returncode == 1 and file.with_suffix(".err").read_text().strip() in result.stderr,
                    f"{file.name}: {args}: {result.stderr}")


def generated(ledger, auditor):
    sized = (ROOT / "tests/ok/dependent_sized.hs").read_text()
    ir, _ = compile_ir(sized, name="Main", flags=("-O0", "--mir-passes=none"))
    auditor.record_ir("DependentSizeABI", ir, verify_ir_safety(ir, require_main=True))
    ex = SymbolicExecutor(parse_module(ir))
    n, i = z3.BitVecs("size_word fin_word", 64)
    ok, result, cut, _ = ex.call(ex.find_function("Data_Sized_eqSize"), [n, i])
    ledger.prove_valid("Data.Sized", "index_ir_exact_size_comparison",
                       z3.And(ok, z3.Not(cut), result == (n == i)),
                       detail="Symbolic execution of the comparison recognized by the true-edge rule.")
    ok, (tag, payload), cut, _ = ex.call(ex.find_function("Data_Sized_mkFin"), [n, i])
    ledger.prove_valid("Data.Sized", "index_ir_checked_fin_introduction",
                       z3.And(ok, z3.Not(cut), tag == z3.If(z3.And(i >= 0, i < n),
                                                           z3.BitVecVal(1, 64), z3.BitVecVal(0, 64)),
                              z3.Implies(tag == 1, payload == i)),
                       detail="All 2^128 inputs to emitted mkFin. No premise on length. "
                              "Payload is observable only for Just.")
    ok, (tag, value), cut, _ = ex.call(ex.find_function("Data_Sized_toSize"), [n])
    ledger.prove_valid("Data.Sized", "index_ir_checked_size_introduction",
                       z3.And(ok, z3.Not(cut), tag == z3.If(n >= 0,
                                                          z3.BitVecVal(1, 64), z3.BitVecVal(0, 64)),
                              z3.Implies(tag == 1, value == n)),
                       detail="Dynamic signed Int to Size boundary. Includes minBound and maxBound.")
    workers = re.findall(r"^define [^\n]+ @fh\d+_Main_rep\(([^)]*)\)", ir, re.M)
    require(len(workers) == 1 and re.fullmatch(r"i64 %\w+, i64 %\w+", workers[0]),
            f"rep acquired a witness argument or split by index: {workers}")

    # Source paths, function names, binder order and line positions agree.
    # Compare every byte including the generated pattern failure messages.
    typed = """module Main where
data Path (n :: Nat) a where { Stop :: forall a. Path 0 a; Push :: forall (k :: Nat) a. a -> Path k a -> Path (k+1) a }
atHead :: Path (n+1) Int -> Int
atHead (Push a _) = a
main :: IO ()
main = withRegion 65536 $ do
  i <- readInt
  printInt (atHead (Push i Stop))
  printInt (atHead (Push 3 (Push i Stop)))
"""
    plain = typed.replace(typed.splitlines()[1], "data Path a = Stop | Push a (Path a)")
    plain = plain.replace("Path (n+1) Int", "Path Int")
    for mode in ("none", "all"):
        flags = ("-O0", "--mir-passes=" + mode)
        a, _ = compile_ir(typed, name="Main", flags=flags)
        b, _ = compile_ir(plain, name="Main", flags=flags)
        same_index_ir(ledger, auditor, "DependentPath", "index_erased_llvm_" + mode, a, b,
                      "Indexed Path at lengths 1 and 2 vs ordinary ADT")

    native = (ROOT / "examples/dependent/Frames.hs").read_text()
    legacy = native.replace("data Format =", "index data Format =")
    for tag in ("Pixels", "Samples"):
        legacy = re.sub(rf"\bFrame {tag}\b", f"Frame '{tag}", legacy)
    require("index data Format" in legacy and "Frame 'Pixels" in legacy and "Frame 'Samples" in legacy
            and "index data Format" not in native and "Frame Pixels" in native and "Frame Samples" in native,
            "the media example must exercise both bare indices")
    for mode, flags in (("O0", ("-O0", "--mir-passes=none")), ("O2", ("-O2",))):
        a, _ = compile_ir(native, name="Main", flags=flags)
        b, _ = compile_ir(legacy, name="Main", flags=flags)
        same_index_ir(ledger, auditor, "DependentFrames", "index_bare_llvm_" + mode, a, b,
                      "Ordinary data with bare indices vs explicit index data and quotes")


def same_index_ir(ledger, auditor, name, prop, a, b, detail):
    require(a == b and a, f"dependent erasure changed LLVM IR ({prop})")
    auditor.record_ir(name + "_" + prop, a, verify_ir_safety(a, require_main=True))
    # Compare all bytes, including function types and pattern failure messages.
    left, right = a.encode(), b.encode()
    key = z3.BitVec("index_ir_chunk_" + prop, 32)

    def word(chunk):
        return z3.BitVecVal(int.from_bytes(chunk, "big"), 2048)

    equal = [z3.Implies(key == pos // 256, word(left[pos:pos+256]) == word(right[pos:pos+256]))
             for pos in range(0, len(left), 256)]
    ledger.prove_valid("Main", prop, z3.And(len(left) == len(right), *equal),
                       kind="translation_validation", detail=f"{detail}, {len(left)} bytes.")


def surface(ledger, tmp):
    key = z3.BitVec("index_surface_choice", 8)

    def table(module, prop, values, spec, detail):
        obs = z3.Or(*[key == i for i, hit in enumerate(values) if hit])
        ledger.prove_valid(module, prop, z3.Implies(z3.ULT(key, len(values)), obs == spec),
                           kind="bounded", detail=detail)

    src = """data Chain (n :: Nat) a where
  Stop :: Chain 0 a
  Add :: a -> Chain n a -> Chain (n + 1) a
first :: forall (n :: Nat) a. Chain (n + 1) a -> a
first (Add x _) = x
ordinary :: Maybe Int -> Int
ordinary (Just x) = x
"""
    run = compile_case(tmp, src, "--repl-check", "-Wall")
    require(run.returncode == 0, run.stderr)
    warnings = [f"match in function {name}" in run.stderr for name in ("first", "ordinary")]
    table("Fhs.Desugar", "index_only_proven_missing_arms", warnings, key == 1,
          "Real -Wall. Stop excluded for successor, Nothing reachable.")
    rows = []
    for option, expected in [("--repl-kind=Chain", "Nat -> * -> *"),
                             ("--repl-kind=Chain 3 Int", " :: *"),
                             ("--repl-info=first", "(n + 1)"),
                             ("--repl-browse=Main", "(n :: Nat)")]:
        p = compile_case(tmp, src, option)
        require(p.returncode == 0, p.stderr)
        rows.append(expected in p.stdout)
    table("Fhs.Repl", "index_surface_queries", rows, z3.BoolVal(True),
          "Actual kind, info and browse queries preserve Nat and indices.")

    syntax = [("foreach", "->"), ("some", "|")]
    for i, (kw, sep) in enumerate(syntax):
        p = compile_case(tmp, f"v :: {kw} (k :: Size) {sep} Vec (k+1) Int", "--dump-ast")
        require(not p.returncode, p.stderr)
        observed = [f"{word} (k :: Size) {arrow}" in p.stdout for word, arrow in syntax]
        table("Fhs.Syntax", "index_binder_" + kw, observed, key == i,
              "Quantifier and delimiter in the parsed AST.")

    diagnoses = []
    for k in ("a", "(n :: Nat)"):
        p = compile_case(tmp, f"f :: forall {k}. Int -> Int\nf x = x", "--repl-check")
        require(not p.returncode or "unchecked Nat binder" in p.stderr, p.stderr)
        diagnoses.append(not p.returncode)
    table("Fhs.Types", "index_no_hm_default", diagnoses, key == 0,
          "An unelaborated Nat binder cannot silently become an ordinary HM variable.")

    # System.Time pulls in instances whose declaring module differs from
    # both the class and the type in the compiler-generated global name.
    instances = []
    for extra in ("", "import System.Time\n"):
        for body in ("sizeInt 7", "primZeroVal ()"):
            instance = f"""import Data.Sized
{extra}data Local = Local
class Measure a where
  measure :: a -> Int
instance Measure Local where
  measure _ = {body}
"""
            p = compile_case(tmp, instance, "--repl-check")
            require(not p.returncode or
                    "unchecked operation on indexed storage: FastPrelude.primZeroVal" in p.stderr,
                    p.stderr)
            instances.append(not p.returncode)
    table("Fhs.Dependent", "index_installed_instances", instances,
          z3.Extract(0, 0, key) == 0,
          "The library import is permitted and cannot exempt user instance bodies from checking.")


def data_as_indices(ledger, tmp):
    """Resolve constructors only in positions whose family expects an enum."""
    key = z3.BitVec("data_index_case", 8)

    def table(module, prop, values, spec, detail):
        actual = z3.Or(*[key == i for i, ok in enumerate(values) if ok])
        ledger.prove_valid(module, prop, z3.Implies(z3.ULT(key, len(values)), actual == spec),
                           kind="bounded", detail=detail)

    # Test both spellings through an alias and a re-export. The same name
    # denotes a type in the first slot and a constructor in the second.
    (tmp / "Display.hs").write_text("""module Display where
data Format = Pixels | Samples
data Pixels = Plain
data Item a (f :: Format) where
  Image :: a -> Item a Pixels
  Audio :: a -> Item a Samples
""")
    (tmp / "Screen.hs").write_text("""module Screen (module Display) where
import Display
""")
    results = []
    for mod in ("Display", "Screen"):
        for mark in ("", "'"):
            for tag in ("Pixels", "Samples"):
                src = f"""import qualified {mod} as D
render :: D.Item D.Pixels {mark}D.{tag}
render = D.Image D.Plain
"""
                p = compile_case(tmp, src, "--repl-check")
                require(p.returncode == 0 or "dependent index mismatch" in p.stderr, p.stderr)
                results.append(p.returncode == 0)
    table("Fhs.Rename", "index_constructor_namespace", results, z3.Extract(0, 0, key) == 0,
          "Family slots, same spelling in both namespaces, qualified and re-exported imports.")

    (tmp / "Other.hs").write_text("module Other where\ndata Color = Pixels | White\n")
    imports = [
        ("import Display", None),
        ("import Display (Item(..), Pixels(..))", "undefined constructor: Pixels"),
        ("import Display (Item(..), Format(..), Pixels(..))", None),
        ("import Display\nimport Other", "ambiguous constructor: Pixels"),
        ("import Display\nimport qualified Other", None),
        ("import Display hiding (Format(..))\nimport Other", "promoted constructor of wrong index kind"),
    ]
    visible = []
    for prefix, msg in imports:
        p = compile_case(tmp, prefix + "\nx :: Item Pixels Pixels\nx = Image Plain", "--repl-check")
        require(not p.returncode or (msg and msg in p.stderr), p.stderr)
        visible.append(p.returncode == 0)
    table("Fhs.Rename", "index_constructor_scope", visible, z3.Extract(0, 0, key) == 0,
          "An ordinary type never authorizes a hidden, ambiguous or wrong-kind constructor.")

    queries = [("D.Pixels", "*"), ("'D.Pixels", "Display.Format"),
               ("D.Samples", "Display.Format"), ("D.Item D.Pixels D.Samples", "*"),
               ("True", "Bool"), ("GT", "FastPrelude.Ordering")]
    replies = []
    for query, expected in queries:
        p = compile_case(tmp, "import qualified Display as D", "--repl-kind=" + query)
        require(p.returncode == 0, p.stderr)
        replies.append(p.stdout.strip() == f"{query} :: {expected}")
    table("Fhs.Repl", "index_constructor_kinds", replies, z3.BoolVal(True),
          "Kind of both homonyms, a visible bare constructor, a full family and built-in kinds.")

    # The witness for Bool is its tag, in declaration order False, True.
    bit, other = z3.Bools("enum_bit enum_other")
    code = z3.If(bit, 1, 0)
    ledger.prove_valid("Fhs.Dependent", "index_bool_tag",
                       z3.And((code == 1) == bit, (code == 0) == z3.Not(bit),
                              z3.If(z3.Not(bit), 0, 1) == code), logic="QF_LIA",
                       detail="True/false refinement and reversal through the canonical not.")
    observations, oracle = [], []
    for cond, pred in (("b", bit), ("not b", z3.Not(bit)), ("other", other)):
        for left in ("Off", "On"):
            for right in ("Off", "On"):
                src = f"""data Lamp (b :: Bool) where
  Off :: Lamp False
  On :: Lamp True
pick :: foreach (b :: Bool) -> Bool -> Lamp b
pick b other = if {cond} then {left} else {right}
"""
                p = compile_case(tmp, src, "--repl-check")
                require(not p.returncode or "dependent index mismatch" in p.stderr, p.stderr)
                observations.append(p.returncode == 0)
                outcome = z3.If(pred, left == "On", right == "On")
                # All assignments to the indexed witness and an independent Bool.
                oracle.append(z3.And(*[z3.substitute(outcome == bit, (bit, z3.BoolVal(a)),
                                                      (other, z3.BoolVal(b)))
                                       for a in (False, True) for b in (False, True)]))
    expectation = z3.Or(*[z3.And(key == j, value) for j, value in enumerate(oracle)])
    table("Fhs.Dependent", "index_bool_branches", observations, expectation,
          "All 12 combinations of direct, negated and independent Bool guards and two result tags.")

    plain = """data Phase = Cold | Hot
partial :: Phase -> Int
partial Cold = 2
"""
    partial = []
    for extra in ("", "newtype T (p :: Phase) = T Int\n"):
        r = compile_case(tmp, plain + extra, "--repl-check")
        require(not r.returncode or "non-exhaustive dependent pattern" in r.stderr, r.stderr)
        partial.append(not r.returncode)
    table("Fhs.Dependent", "index_enum_activation", partial, key == 0,
          "An unused finite type alone does not switch ordinary programs to dependent checking.")


def revisions(tmp):
    """An import changing only an erased index must invalidate checked MIR."""
    main = tmp / "Main.hs"
    dep = tmp / "Lengths.hs"
    main.write_text("""module Main where
import Lengths
k :: Cell 1
k = new
main :: IO ()
main = return ()
""")
    text = """module Lengths where
data Cell (n :: Nat) where
  C :: Cell 1
new :: Cell 1
new = C
"""
    dep.write_text(text)
    with subprocess.Popen([FHS, "--incremental", "-S", "Main.hs", "-o", "cache.ll"],
                          cwd=tmp, env=dict(os.environ, FASTHS_DIR=str(ROOT)),
                          stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          text=True) as proc:
        import threading
        timer = threading.Timer(45, proc.kill)
        timer.start()
        try:
            for state in ("miss", "hit"):
                proc.stdin.write("build\n")
                proc.stdin.flush()
                msg = proc.stdout.readline().strip()
                require(msg.endswith("mir=" + state), "unexpected dependency cache status " + msg)
            stamp = dep.stat()
            dep.write_text(text.replace("Cell 1", "Cell 2"))
            os.utime(dep, ns=(stamp.st_atime_ns, stamp.st_mtime_ns))
            out, err = proc.communicate("build\n", timeout=15)
            require(proc.returncode == 1 and "dependent index mismatch" in err and not out,
                    "stale dependent cache hit or wrong error: " + out + err)
        finally:
            timer.cancel()
            if proc.poll() is None:
                proc.kill()

    # The canonical name alone does not confer the installed equality grant.
    (tmp / "Data").mkdir()
    storage = tmp / "Data/Vector.hs"
    storage.write_text((ROOT / "lib/Data/Vector.hs").read_text())
    p = compile_case(tmp, "import Data.Sized", "--repl-check", "-i.")
    require(p.returncode == 1 and "requires installed storage" in p.stderr,
            "a search-path replacement was trusted as indexed storage: " + p.stderr)
    storage.unlink()
    (tmp / "Data/Sized.hs").write_text("module Data.Sized where\neqSize a b = True\n")
    p = compile_case(tmp, "import Data.Sized", "--repl-check", "-i.")
    require(p.returncode == 1 and "requires the installed implementation" in p.stderr,
            "shadow module acquired the installed proof grant: " + p.stderr)


def linear_kernel(ledger):
    valid = ledger.prove_valid
    x, y, a, b, p, q, r = z3.Ints("dep_x dep_y dep_a dep_b dep_p dep_q dep_r")
    valid("Fhs.Dependent", "index_integer_cut",
          z3.Implies(z3.And(p > 0, r >= 0, r < p),
                     (p * (x + q) + r >= 0) == (x + q >= 0)),
          logic="QF_NIA", detail="Floor the constant after dividing variable coefficients by p.")
    valid("Fhs.Dependent", "index_elimination_pair",
          z3.Implies(z3.And(p > 0, q > 0, p*x + a >= 0, b - q*x >= 0),
                     q*(p*x+a) + p*(b-q*x) == q*a+p*b),
          logic="QF_NIA", detail="Opposite pivots eliminate x exactly.")
    valid("Fhs.Dependent", "index_positive_combination",
          z3.Implies(z3.And(p > 0, q > 0, a >= 0, b >= 0), p*a + q*b >= 0),
          logic="QF_NIA", kind="inductive",
          detail="Every pairwise consequence preserves any satisfying integral assignment.")
    valid("Fhs.Dependent", "index_integral_pivot",
          z3.Implies(z3.And(p != 0, a == -p*q), (p*x+a == 0) == (x == q)),
          logic="QF_NIA", detail="A nonunit pivot is only used after exact coefficient division.")
    valid("Fhs.Dependent", "index_discrete_complement",
          z3.And((x < y) == (y-x-1 >= 0), (x < 0) == (-x-1 >= 0),
                 (x == y) == z3.And(x-y >= 0, y-x >= 0)),
          logic="QF_LIA", detail="Normalize strict comparisons, negation and equality.")
    valid("Fhs.Dependent", "index_fin_slice",
          z3.Implies(z3.And(x >= 0, y >= 0, x+y <= a, b >= 0, b < y),
                     z3.And(x+b >= 0, x+b < a)),
          logic="QF_LIA", detail="A valid index in a sliced view selects a valid original element.")
    ledger.prove_sat("Fhs.Dependent", "index_relaxed_bound_mutant",
                     z3.And(x >= 0, x <= a, x >= a, a > 0), logic="QF_LIA",
                     detail="Relaxing the strict Fin bound to <= admits one-past-end.")


def linear_decisions(ledger, tmp):
    # Compile before consulting the independent unbounded integer oracle.
    # The same skeleton forces obligation checking at an actual application.
    x, y, n = z3.Ints("ix_left ix_right ix_cap")
    source = """import Data.Sized
test :: forall (n :: Nat) a. foreach (x :: Size) -> foreach (y :: Size) ->
        ({assume}) => Vec n a -> Vec y a
test x y xs = slice x y xs
"""
    cases = [
        ("x <= n, y <= n", z3.And(x <= n, y <= n)),
        ("2*x + 2*y <= 2*n + 1", 2*x + 2*y <= 2*n + 1),
        ("3*x + 3*y < 3*n + 4", 3*x + 3*y < 3*n + 4),
        ("3*x + 3*y < 3*n + 3", 3*x + 3*y < 3*n + 3),
        ("x <= y, n >= 2*y", z3.And(x <= y, n >= 2*y)),
        ("x < y, 2*y <= n + 2", z3.And(x < y, 2*y <= n + 2)),
        ("x + y == n", x+y == n),
        ("y <= n - x", y <= n-x),
        ("y <= n - x + 1", y <= n-x+1),
        ("2*(n - x) > 2*y - 1", 2*(n-x) > 2*y-1),
        ("x + 1 == y, n > 2*x", z3.And(x+1 == y, n > 2*x)),
        ("n >= 18446744073709551614", n >= 2**64-2),
        ("n >= 18446744073709551613", n >= 2**64-3),
        ("x + 2*y <= n + 1, y > 0", z3.And(x+2*y <= n+1, y > 0)),
        ("x + 2*y <= n + 1, y >= 0", z3.And(x+2*y <= n+1, y >= 0)),
    ]
    observed, answer = [], []
    for j, (text, formula) in enumerate(cases):
        run = compile_case(tmp, source.format(assume=text), "--repl-check")
        require(run.returncode == 0 or "cannot prove index constraint" in run.stderr, run.stderr)
        domain = z3.And(x >= 0, y >= 0, n >= 0, x < 2**63, y < 2**63, formula)
        nonempty = z3.SolverFor("QF_LIA")
        nonempty.add(domain)
        require(nonempty.check() == z3.sat, f"vacuous antecedent {text}")
        # Also require a complete matrix in the audit, including decisions
        # supported by concrete SAT witnesses for invalid implications.
        nonempty.add(x+y > n)
        verdict = nonempty.check()
        require(verdict in (z3.sat, z3.unsat), f"undecided slice: {text}")
        observed.append(run.returncode == 0)
        answer.append(verdict == z3.unsat)
        prop = f"index_compiled_linear_{j:02}"
        if run.returncode:
            ledger.prove_sat("Fhs.Dependent", prop, z3.And(domain, x+y > n),
                             logic="QF_LIA", detail="Compiler refused slice under " + text)
        else:
            ledger.prove_valid("Fhs.Dependent", prop, z3.Implies(domain, x+y <= n),
                               logic="QF_LIA", detail="Compiler accepted slice under " + text)

    choice = z3.BitVec("linear_choice", 8)
    mask = lambda results: z3.Or(*[choice == j for j, ok in enumerate(results) if ok])
    ledger.prove_valid("Fhs.Dependent", "index_compiled_linear_matrix",
                       z3.And(len(observed) == 15, mask(observed) == mask(answer)), kind="bounded",
                       detail="Real slice judgments compared with independent integer satisfiability.")

    (tmp / "Wire.hs").write_text("""module Wire where
index data Mode = Send | Receive
data Message (k :: Mode) where
  Sent :: Message 'Send
  Received :: Message 'Receive
""")
    values = []
    for left in ("Sent", "Received"):
        for right in ("Sent", "Received"):
            code = f"""import qualified Wire as W
f :: foreach (m :: W.Mode) -> W.Message m
f W.Send = W.{left}
f W.Receive = W.{right}
g :: W.Message 'W.Send -> W.Message 'W.Send
g x = x
"""
            r = compile_case(tmp, code, "--repl-check")
            require(not r.returncode or "dependent index mismatch" in r.stderr, r.stderr)
            values.append(not r.returncode)
    k = z3.BitVec("enum_choice", 2)
    good = z3.Or(*[k == j for j, result in enumerate(values) if result])
    for module in ("Fhs.Lexer", "Fhs.Rename", "Fhs.Dependent"):
        ledger.prove_valid(module, "index_promoted_branches", good == (k == 1),
                           kind="bounded", detail="All four qualified two-way constructor assignments.")


def branch_decisions(ledger, tmp):
    x, n = z3.Ints("guard_i guard_n")
    s, t = x < n, n > 0
    guards = [
        ("ltSize i n && ltSize 0 n", z3.And(s, t), True),
        ("ltSize i n || ltSize 0 n", z3.Or(s, t), True),
        ("leSize n i || leSize n 0", z3.Or(z3.Not(s), z3.Not(t)), False),
        ("leSize n i && leSize n 0", z3.And(z3.Not(s), z3.Not(t)), False),
        ("not (leSize n i)", z3.Not(z3.Not(s)), True),
        ("not (leSize n i)", z3.Not(z3.Not(s)), False),
    ]
    failures = []
    for j, (expr, guard, positive) in enumerate(guards):
        true, false = "fin n i", 'error "outside"'
        if not positive:
            true, false = false, true
        source = f"""import Data.Sized
test :: foreach (n :: Size) -> foreach (i :: Size) -> Fin n
test n i = if {expr} then {true} else {false}
"""
        p = compile_case(tmp, source, "--repl-check")
        require(p.returncode == 0 or "cannot prove index constraint" in p.stderr, p.stderr)
        selected = guard if positive else z3.Not(guard)
        feasible = z3.And(n >= 0, n < 2**63, x >= 0, x < 2**63, selected)
        if p.returncode:
            ledger.prove_sat("Fhs.Dependent", "index_bad_guard_" + str(j),
                             z3.And(feasible, x >= n), logic="QF_LIA",
                             detail="The rejected branch permits an out-of-range index.")
        else:
            failures.append(z3.And(feasible, x >= n))
    require(len(failures) == 3, "unexpected number of accepted guards")
    ledger.prove_unsat("Fhs.Dependent", "index_boolean_refinements", z3.Or(*failures),
                       logic="QF_LIA", detail="Direct &&, || and not. Check both polarities "
                       "against independent truth conditions for each accepted branch.")

    # The selected format must agree with the *same* existential payload.
    src = (ROOT / "examples/dependent/Frames.hs").read_text()
    src = src.split("module Main where\n", 1)[1].split("\nmain :: IO ()", 1)[0]
    choices = []
    for pixels in ("imageBytes", "audioBytes"):
        for samples in ("imageBytes", "audioBytes"):
            test = src.replace("printInt (imageBytes frame)", f"printInt ({pixels} frame)", 1)
            test = test.replace("Samples -> printInt (audioBytes frame)",
                                f"Samples -> printInt ({samples} frame)", 1)
            p = compile_case(tmp, test, "--repl-check")
            require(p.returncode == 0 or "dependent index mismatch" in p.stderr, p.stderr)
            choices.append(p.returncode == 0)
    k = z3.BitVec("frame_choice", 2)
    accept = z3.Or(*[k == j for j, ok in enumerate(choices) if ok])
    ledger.prove_valid("Fhs.Dependent", "index_mixed_package", accept == (k == 1), kind="bounded",
                       detail="Mixed Nat and format family, all four choices after nested unpacking.")


def projected_load(ir, known, span, index, element="i64"):
    """Check the entire worker chain. Project the real, straight-line LLVM
    computations just before the guard branch and the byte address GEP.
    Equal offsets into the same immutable base imply equal load results.
    """
    width = {"i64": 8, "double": 8, "i1": 1}[element]

    def worker(suffix):
        match = re.search(rf"^define internal fastcc {element} @(fh\d+_" + suffix +
                          r")\(%fast.list (%\w+), i64 (%\w+)\)[^\n]*\{\nentry:\n(.*?)^\}",
                          ir, re.S | re.M)
        require(match, "missing packed worker " + suffix)
        return match.groups()

    reader, xs, i, ordinary = worker("Data_Vector__")
    _, view, pos, typed = worker("Data_Sized_index")

    def direct(xs, i, primitive):
        return (f"  %t0 = call ptr @fh_packed_{primitive}(%fast.list {xs}, i64 {i}, "
                f"i64 ptrtoint (ptr getelementptr ({element}, ptr null, i64 1) to i64))\n"
                f"  %t1 = load {element}, ptr %t0\n  ret {element} %t1\n")

    require(ordinary == direct(xs, i, "at"), "ordinary vector access lost its trap")
    expected = (direct(view, pos, "known") if known else
                f"  %t0 = tail call fastcc {element} @{reader}(%fast.list {view}, i64 {pos})\n"
                f"  ret {element} %t0\n")
    require(typed == expected, "unexpected typed access or operand substitution: " + typed)

    def body(name):
        pattern = (r"^define internal ptr @fh_packed_" + name +
                   r"\(%fast.list %xs, i64 %i, i64 %stride\) alwaysinline nounwind \{\n(.*?)^\}")
        m = re.search(pattern, ir, re.S | re.M)
        require(m, "missing emitted packed helper")
        return m[1]

    guard, sep, tail = body("at").partition("  br i1 %ok, label %read, label %trap\n")
    require(sep and tail == "read:\n  %slot = call ptr @fh_packed_known(%fast.list %xs, "
            "i64 %i, i64 %stride)\n  ret ptr %slot\ntrap:\n  call void @fast_rt_panic(ptr @.list_bounds)\n"
            "  unreachable\n", "unknown guard or error path")
    address, sep, tail = body("known").partition("  %slot = getelementptr inbounds i8, ptr %head, i64 %offset\n")
    require(sep and tail == "  ret ptr %slot\n" and
            "  %head = extractvalue %fast.list %xs, 0\n" in address, "wrong packed base or stride")
    projected = ("define internal i1 @accepted(%fast.list %xs, i64 %i, i64 %stride) {\nentry:\n" +
                 guard + "  ret i1 %ok\n}\n"
                 "define internal i64 @offset(%fast.list %xs, i64 %i, i64 %stride) {\nentry:\n" +
                 address + "  ret i64 %offset\n}\n")
    ex = SymbolicExecutor(parse_module(ir + "\n" + projected))
    args = [(("ptr", 1, ()), span), index, z3.BitVecVal(width, 64)]
    results = []
    for name in ("accepted", "offset"):
        ok, value, cut, _ = ex.call(name, args)
        require(z3.is_true(z3.simplify(z3.And(ok, z3.Not(cut)))), "incomplete helper projection")
        results.append(value)
    return results


def index_translation(ledger, auditor):
    src = (ROOT / "tests/ok/dependent_linear.hs").read_text()
    span, i, length = z3.BitVecs("packed_encoding fin_index size_length", 64)
    view = span >> 1
    count = z3.If(view < 0, -view, view)
    finite = z3.And(i >= 0, i < length, length == count)
    reference = z3.If(view < 0, -i, i) * 8
    ledger.prove_valid("Fhs.MirBounds", "index_packed_contract",
                       z3.Implies(finite, z3.And(z3.ULT(i, count), view != 0,
                                                 (span < 0) == (view < 0))),
                       detail="Signed packed span, including reverse and tagged empty encodings.")
    ledger.prove_sat("Fhs.MirBounds", "index_other_view_mutant",
                     z3.And(i >= 0, i < length, z3.Not(z3.ULT(i, count)), count > 0),
                     detail="A different view can be shorter than the view that supplied Fin.")
    widths = (ROOT / "tests/ok/dependent_widths.hs").read_text()
    for mode in ("none", "bounds", "all", "default"):
        flags = ("-O2",) if mode == "default" else ("-O0", "--mir-passes=" + mode)
        ir, mir = compile_ir(src, name="Main", flags=flags, dump_mir=True)
        auditor.record_ir("IndexTV_"+mode, ir, verify_ir_safety(ir, require_main=True))
        wide, _ = compile_ir(widths, name="Main", flags=flags)
        auditor.record_ir("IndexWidths_" + mode, wide, verify_ir_safety(wide, require_main=True))
        reads = [projected_load(llvm, mode != "none", span, i, ty)
                 for llvm, ty in ((ir, "i64"), (wide, "i1"), (wide, "double"))]
        if mode == "none":
            ex = SymbolicExecutor(parse_module(ir))
            for fn, cond in (("ltSize", i < length), ("leSize", i <= length)):
                ok, ret, cut, _ = ex.call(ex.find_function("Data_Sized_"+fn), [i, length])
                ledger.prove_valid("Data.Sized", "index_ir_"+fn, z3.And(ok, z3.Not(cut), ret == cond),
                                   detail="Exact emitted Size comparison on both branch outcomes.")
            k = z3.BitVec("slice_length", 64)
            ok, ret, cut, _ = ex.call(ex.find_function("Data_Sized_fitsSlice"), [i, k, length])
            ext = lambda t: z3.ZeroExt(1, t)
            ledger.prove_valid("Data.Sized", "index_ir_fitsSlice",
                               z3.Implies(z3.And(i >= 0, k >= 0, length >= 0),
                                          z3.And(ok, z3.Not(cut), ret == z3.ULE(ext(i)+ext(k), ext(length)))),
                               detail="Actual branch and subtraction against an exact 65-bit sum.")
            ok, ret, cut, _ = ex.call(ex.find_function("Data_Sized_fin"), [length, i])
            ledger.prove_valid("Data.Sized", "index_ir_fin",
                               z3.Implies(finite, z3.And(ok, z3.Not(cut), ret == i)),
                               detail="The certified constructor preserves the index argument.")
            ok, ret, cut, _ = ex.call(ex.find_function("Data_Sized_sizeOf"), [(("ptr", 1, ()), span)])
            ledger.prove_valid("Data.Sized", "index_ir_sizeOf",
                               z3.And(ok, z3.Not(cut), ret == count, ret >= 0),
                               detail="Actual Vec projection agrees with the guard for both directions.")
            ok, (tag, value), cut, _ = ex.call(ex.find_function("Data_Sized_finFor"),
                                              [(("ptr", 1, ()), span), i])
            other = z3.BitVec("dot_second_span", 64) >> 1
            other_count = z3.If(other < 0, -other, other)
            same = count == other_count
            ledger.prove_valid("Data.Sized", "index_ir_dot_step",
                               z3.And(ok, z3.Not(cut), (tag == 1) == z3.ULT(i, count),
                                      z3.Implies(z3.And(same, tag == 1),
                                                 z3.And(value == i, z3.ULT(value, other_count),
                                                        i + 1 > i, i + 1 <= count)),
                                      z3.Implies(i == count, tag == 0)), kind="inductive",
                               detail="Actual finFor. Each iteration yields the same index for both "
                                      "packed views, advances without wrap, and stops at the length.")
            original = reads
        else:
            require("prim[fast.packedAtKnown]" in mir, "bounds rewrite inactive")
            expected = (reference, z3.If(view < 0, -i, i), reference)
            theorem = z3.And(*[
                z3.And(before == z3.ULT(i, count), accept == before,
                       z3.Implies(finite, z3.And(before, base == address, offset == base)))
                for (before, base), (accept, offset), address in zip(original, reads, expected, strict=True)
            ])
            ledger.prove_valid("Fhs.MirBounds", "TV_bounds_index_"+mode, theorem,
                               kind="translation_validation",
                               detail="Actual i64, i1 and double LLVM workers, trap and byte offsets. "
                                      "The ordinary read keeps all failures. Fin discharges the typed guard.")


def boundaries(ledger, auditor):
    def fixture(name):
        src = (ROOT / f"tests/ok/dependent_{name}.hs").read_text()
        ir, _ = compile_ir(src, name="Main", flags=("-O0", "--mir-passes=none"))
        auditor.record_ir("Dependent_" + name, ir, verify_ir_safety(ir, require_main=True))
        return SymbolicExecutor(parse_module(ir))

    valid = ledger.prove_valid
    ex = fixture("conversion")
    acc, digit = z3.BitVecs("limb_acc limb_digit", 64)
    ok, result, cut, _ = ex.call(ex.find_function("Data_Sized_pushLimb"), [acc, digit])
    base = 10**9
    # A full unsigned 64-bit accumulator times 10^9 plus a 64-bit limb
    # fits in 96 bits. In particular this oracle cannot agree by wrapping.
    exact = z3.ZeroExt(32, acc) * base + z3.ZeroExt(32, digit)
    accepted = z3.And(acc >= 0, digit >= 0, digit < base, z3.ULT(exact, 2**63))
    valid("Data.Sized", "index_ir_checked_limb",
          z3.And(ok, z3.Not(cut), result == z3.If(accepted, z3.Extract(63, 0, exact), -1)),
          detail="Emitted multiply-add across all pairs of Int words. Invalid digits, a previous "
                 "failure and overflow propagate the invalid sentinel.")

    n = z3.Int("literal_nat")
    lo, mid, high = n % base, (n / base) % base, n / (base * base)
    valid("Fhs.Spec", "index_size_literal_identity",
          z3.Implies(z3.And(n >= 0, n < 2**63),
                     z3.And(high >= 0, high <= 9, mid >= 0, mid < base, lo >= 0, lo < base,
                            high * base + mid <= (2**63-1) // base,
                            (high * base + mid) * base + lo == n)), logic="QF_LIA",
          detail="Nonnegative Int -> fromInt limbs -> checked Size is the identity, "
                 "including the largest third limb. Missing leading digits denote zero.")
    ok, folded, cut, _ = ex.call(ex.find_function("Main_literal"), [acc])
    ref = z3.BitVecVal(0, 64)
    for limb in (9, 223372036, 854775807):
        step_ok, ref = ex.call_checked(ex.find_function("Data_Sized_pushLimb"),
                                       [ref, z3.BitVecVal(limb, 64)])
        ok = z3.And(ok, step_ok)
        ref = z3.simplify(ref)
    valid("Fhs.Spec", "index_literal_llvm",
          z3.And(ok, z3.Not(cut), ref == 2**63-1, folded == acc + ref),
          kind="translation_validation",
          detail="The actual folded Size literal at maxBound and the emitted dynamic decoder "
                 "on its three canonical limbs agree for every subsequent wrapping addition.")

    ex = fixture("adapters")
    m, n, z = z3.BitVecs("shape_m shape_n shape_z", 64)
    ok, fits, cut, _ = ex.call(ex.find_function("Data_Matrix_Sized_fits"), [m, n])
    limit = (2**63-1) // 8
    valid("Data.Matrix.Sized", "index_ir_matrix_guard",
          z3.And(ok, z3.Not(cut), fits == z3.And(m >= 0, n >= 0,
                                                z3.Or(m == 0, n <= z3.BitVecVal(limit, 64) / m))),
          detail="Actual guard rejects negative dimensions and handles zero before division.")
    x, y, q, r = z3.Ints("matrix_rows matrix_cols matrix_quot matrix_rem")
    valid("Data.Matrix.Sized", "index_matrix_bytes",
          z3.Implies(z3.And(x > 0, y >= 0, q >= 0, r >= 0, r < x, q*x + r == limit),
                     (y <= q) == (8*x*y <= 2**63-1)), logic="QF_NIA",
          detail="Exact nonzero-row division criterion for both allocation and product output.")
    view = (("ptr", 77, ()), z)
    ok, rows, cut, _ = ex.call(ex.find_function("Numeric_Sparse_Sized_rows"), [(m, n, z, view, view, view)])
    valid("Numeric.Sparse.Sized", "index_ir_csr_rows",
          z3.And(z3.Not(cut), ok == (m >= 0), z3.Implies(ok, rows == m)),
          detail="The installed CSR projection checks and returns precisely the first dimension.")
    for step in (2, 4):
        ok, ret, cut, _ = ex.call(ex.find_function("Data_Media_Sized_matches"),
                                  [z3.BitVecVal(step, 64), n, view])
        wide = lambda x: z3.ZeroExt(3, x)
        valid("Data.Media.Sized", "index_ir_media_bytes_" + str(step),
              z3.Implies(z3.And(n >= 0, z >= 0),
                         z3.And(ok, z3.Not(cut), ret == (wide(n)*step == wide(z)))),
              detail="Emitted quotient and remainder check vs non-wrapping byte count.")


def run_all(ledger, auditor):
    kernel(ledger)
    linear_kernel(ledger)
    with tempfile.TemporaryDirectory(prefix="dependent-") as tmp:
        decisions(ledger, Path(tmp))
        linear_decisions(ledger, Path(tmp))
        branch_decisions(ledger, Path(tmp))
        surface(ledger, Path(tmp))
        data_as_indices(ledger, Path(tmp))
        # Cache and module-identity probes install a substitute Data.Sized.
        # Keep it out of the search path of every subsequent client.
        with tempfile.TemporaryDirectory(prefix="dependent-cache-") as cache:
            revisions(Path(cache))
        run_static(ledger, auditor, Path(tmp), compile_case, same_index_ir)
        run_extensions(ledger, auditor, Path(tmp), compile_case, same_index_ir)
        verify_recursive_indices.laws(ledger)
        verify_recursive_indices.decisions(ledger, Path(tmp), compile_case)
        verify_recursive_indices.erasure(ledger, auditor, same_index_ir)
        verify_advanced_indices.laws(ledger)
        verify_advanced_indices.decisions(ledger, Path(tmp), compile_case)
        verify_shape_evidence.laws(ledger)
        verify_shape_evidence.decisions(ledger, Path(tmp), compile_case)
    verify_shape_evidence.translations(ledger, auditor)
    verify_dependent_kernels.translations(ledger, auditor)
    verify_zip.translations(ledger, auditor)
    verify_indexed_views.laws(ledger)
    verify_indexed_views.translations(ledger, auditor, projected_load)
    generated(ledger, auditor)
    index_translation(ledger, auditor)
    boundaries(ledger, auditor)
