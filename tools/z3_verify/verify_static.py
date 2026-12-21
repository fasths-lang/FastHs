"""Proofs for the closed static fragment and bounded IO sequence admission."""
import re

import z3

from compiler_bridge import compile_ir
from ir_safety import parse_module, verify_ir_safety
from proof import require
from symexec import SymbolicExecutor


def laws(ledger):
    n, base, stride, left, right = z3.Ints("sf_n sf_base sf_stride sf_left sf_right")
    valid = ledger.prove_valid
    valid("Fhs.Static", "static_predecessor",
          z3.Implies(n >= 0, z3.And(z3.Xor(n == 0, n > 0),
                                    z3.Implies(n > 0, z3.And(n-1 >= 0, n-1 < n, (n-1)+1 == n)))),
          logic="QF_LIA", detail="Zero and successor partition Nat and the passed predecessor strictly decreases.")
    valid("Fhs.Static", "static_affine_step",
          z3.Implies(z3.And(n >= 0, base >= 0, stride >= 0),
                     z3.And(base + 0 * stride == base,
                            (base + n*stride) + stride == base + (n+1)*stride,
                            base + n*stride >= 0)),
          kind="inductive", logic="QF_NIA", detail="Base and successor with the same other parameters.")
    ledger.prove_sat("Fhs.Static", "static_permuted_parameters",
                     z3.And(left == 1, right == 3, right + 1 != left + 1), logic="QF_LIA",
                     detail="F 0 a b = a and F 1 a b = F 0 b a + 1 invalidates the shortcut.")
    valid("Fhs.Static", "static_sibling_budget",
          z3.Implies(z3.And(n > 0, left >= 0, left < n, right >= 0, right <= left),
                     z3.And(right < n, (n-left) + (left-right) == n-right)),
          kind="inductive", logic="QF_LIA", detail="Both siblings spend the same decreasing evaluation budget.")
    valid("Fhs.Spec", "static_io_sequence_bound",
          z3.Implies(z3.And(n >= 1, n <= 256, left == 256-n, left > 1),
                     z3.And(256-(n+1) == left-1, left-1 > 0, n+2 <= 256)),
          kind="inductive", logic="QF_LIA",
          detail="A link consumes one slot while reserving one for the final action.")


def judgments(ledger, tmp, compile_case):
    key = z3.BitVec("sf_case", 8)

    def table(module, prop, values, spec, detail):
        actual = z3.Or(*[key == i for i, ok in enumerate(values) if ok])
        ledger.prove_valid(module, prop, z3.Implies(z3.ULT(key, len(values)), actual == spec),
                           kind="bounded", detail=detail)

    (tmp / "Shape.hs").write_text("""module Shape (Scale, SizeOf, Change, Mode(..)) where
data Mode = RGB | Audio
type family Change (f :: Mode) :: Mode where
  Change RGB = Audio
  Change Audio = RGB
type family Scale (n :: Nat) (base :: Nat) :: Nat where
  Scale (i + 1) a = 3 + Scale i a
  Scale 0 a = a
type family SizeOf (f :: Mode) :: Nat where
  SizeOf RGB = 4
  SizeOf Audio = 2
""")
    hdr = """import qualified Shape as S
newtype Buffer (n :: Nat) = Buffer Int
"""
    observations = []
    for i in (0, 1, 2, 8):
        for mode, b in (("RGB", 2), ("Audio", 4)):
            for delta in (-1, 0, 1):
                text = hdr + f"""f :: Buffer (S.Scale {i} (S.SizeOf (S.Change S.{mode}))) -> Buffer {3*i+b+delta}
f x = x
"""
                p = compile_case(tmp, text, "--repl-check")
                require(not p.returncode or "dependent index mismatch" in p.stderr, p.stderr)
                observations.append(p.returncode == 0)
    table("Fhs.Rename", "static_cross_module", observations, z3.URem(key, 3) == 1,
          "Qualified families, constructor lookup, composed enum result and two-argument recursion.")

    symbolic = []
    for a in (2, 3, 4):
        for b in (6, 7, 8):
            text = hdr + f"""f :: Buffer (S.Scale n 7) -> Buffer ({a} * n + {b})
f x = x
"""
            p = compile_case(tmp, text, "--repl-check")
            require(not p.returncode or "dependent index mismatch" in p.stderr, p.stderr)
            symbolic.append(p.returncode == 0)
    table("Fhs.Dependent", "static_symbolic_identity", symbolic, key == 4,
          "Only slope three and intercept seven agree for all natural counts.")

    rules = ["F 0 = 1", "F (k + 1) = 2 * F k", "F x = x"]
    decisions = []
    for bits in range(8):
        body = "; ".join(r for j, r in enumerate(rules) if bits & (1 << j))
        src = "type family F (n :: Nat) :: Nat where { " + body + " }\n"
        p = compile_case(tmp, src, "--repl-check")
        require(not p.returncode or any(m in p.stderr for m in ("non-exhaustive type family",
                                                                "overlapping type family")), p.stderr)
        decisions.append(p.returncode == 0)
    table("Fhs.Static", "static_nat_partition", decisions, z3.Or(key == 3, key == 4),
          "Every subset of zero, successor and variable, including unused and empty definitions.")

    queries = [("S.Scale", "Nat -> Nat -> Nat"), ("S.Scale 2 8", "Nat = 14"),
               ("S.SizeOf (S.Change S.RGB)", "Nat = 2"), ("Buffer (S.Scale 3 2)", "*")]
    outputs = []
    for query, expected in queries:
        p = compile_case(tmp, hdr, "--repl-kind=" + query)
        require(not p.returncode, p.stderr)
        outputs.append(p.stdout.strip() == f"{query} :: {expected}")
    table("Fhs.Repl", "static_kind_queries", outputs, z3.BoolVal(True),
          "Query the full kind, a numeral, a composed call and an indexed type.")

    definition = "type family Grow (n :: Nat) :: Nat where\n  Grow 0 = 1\n  Grow (k + 1) = 2 * Grow k\n"
    ast = compile_case(tmp, definition, "--dump-ast")
    require(not ast.returncode, ast.stderr)
    table("Fhs.Syntax", "static_equation_display",
          [s in ast.stdout for s in ("type family Grow (n :: Nat) :: Nat", "Grow 0 = 1",
                                      "Grow (k + 1) = (2 * (Grow k))")],
          z3.BoolVal(True), "Printed equations preserve the binder, both patterns and operand order.")
    parsed = []
    for change in (definition, definition.replace("Grow 0", "Other 0"),
                   definition.replace("(n :: Nat)", "n"), definition.replace("Grow 0", "Grow 0 y")):
        p = compile_case(tmp, change, "--repl-check")
        require(not p.returncode or "type family" in p.stderr, p.stderr)
        parsed.append(not p.returncode)
    table("Fhs.Parser", "static_rule_header", parsed, key == 0,
          "Name, parameter annotation and arity checked even without any calls.")


def sequence_trace(ir, length):
    events = []

    def output(args, mem, path):
        require(len(args) == 1, "print arity")
        events.append((path, args[0]))
        return z3.BoolVal(True), None, mem

    ex = SymbolicExecutor(parse_module(ir), max_call_depth=length+8,
                          external_models={"fast_rt_print_int": output})
    ok, _, cut, _ = ex.call(ex.find_function("Main_main"), [z3.BitVecVal(0, 8)])
    require(len(events) == length, "wrong number of IO events")
    return z3.And(ok, z3.Not(cut), *[z3.And(path, value == i+1)
                                      for i, (path, value) in enumerate(events)])


def translations(ledger, auditor, same_index_ir):
    src = """module Main where
import Data.Sized
type family Pow (n :: Nat) :: Nat where
  Pow 0 = 1
  Pow (k + 1) = 2 * Pow k
at :: Vec (Pow 3) Int -> Int
at v = index v (fin 8 7)
main :: IO ()
main = withRegion 65536 (printInt (at (tabulate 8 finInt)))
"""
    plain = re.sub(r"(?m)^(type family Pow .*|  Pow .*)$", "", src).replace("(Pow 3)", "8")
    chain = ("module Main where\nmain :: IO ()\nmain = withRegion 16777216 $ do\n"
             + "".join(f"  printInt {i}\n" for i in range(1, 129)))
    for level in ("O0", "O2"):
        opts = ("-" + level,)
        static, _ = compile_ir(src, name="Main", flags=opts)
        explicit, _ = compile_ir(plain, name="Main", flags=opts)
        same_index_ir(ledger, auditor, "Static", "static_erasure_" + level, static, explicit,
                      "A recursive static length vs the literal in the same LLVM program")
        ir, _ = compile_ir(chain, name="Main", flags=opts)
        auditor.record_ir("IOSequence_" + level, ir, verify_ir_safety(ir, require_main=True))
        ledger.prove_valid("Fhs.Spec", "static_io_trace_" + level, sequence_trace(ir, 128),
                           kind="translation_validation",
                           detail="Execute the emitted main worker and every call, checking all 128 print events.")


def run_static(ledger, auditor, tmp, compile_case, same_index_ir):
    laws(ledger)
    judgments(ledger, tmp, compile_case)
    translations(ledger, auditor, same_index_ir)
