"""Index identities and real compiler decisions for payloads, products and schemes."""
import z3
from compiler_bridge import compile_ir
from proof import require


def laws(ledger):
    x, y, a, b, p, z = z3.Ints("xp_x xp_y xp_a xp_b xp_arity xp_nullary")
    valid = ledger.prove_valid
    tree = z3.Datatype("Promoted")
    tree.declare("Empty")
    tree.declare("Leaf", ("value", z3.IntSort()))
    tree.declare("Node", ("left", tree), ("key", z3.IntSort()), ("right", tree))
    tree = tree.create()
    l, r, u, v = z3.Consts("xp_l xp_r xp_u xp_v", tree)
    valid("Fhs.Dependent", "payload_injective",
          z3.And(tree.Empty != tree.Leaf(0), tree.Node(l, x, r) != tree.Leaf(y),
                 (tree.Node(l, x, r) == tree.Node(u, y, v)) == z3.And(l == u, x == y, r == v),
                 l != tree.Node(u, x, tree.Node(l, y, r))),
          logic="ALL", detail="Free constructors have ordered injective fields, disjoint heads and finite subtrees.")
    valid("Fhs.Dependent", "product_substitution",
          z3.Implies(x == a+b, (x+y)*x == a*a+2*a*b+b*b+y*a+y*b),
          logic="QF_NIA", detail="Distributing a substituted variable through every occurrence, including a square.")
    valid("Fhs.Dependent", "product_lift",
          z3.Implies(z3.And(x >= a, y >= b, y >= 0),
                     z3.And((x-a)*(y-b) >= 0, x*y >= a*y, y*y >= y)),
          logic="QF_NIA", detail="Nonnegative row products, variable scaling and the discrete square cut.")
    valid("Fhs.Dependent", "integer_split",
          z3.Implies(z3.And(b >= 0, x >= b, x <= a, a-b < 16),
                     z3.Or(*[z3.And(x == b+j, b+j <= a) for j in range(16)])),
          logic="QF_LIA", detail="Every remaining Nat belongs to one of the small-domain branches.")
    ledger.prove_sat("Fhs.Dependent", "zero_factor_mutant",
                     z3.And(x >= 0, a >= 0, b >= 0, a*x == b*x, a != b),
                     logic="QF_NIA", detail="Equal products do not license cancellation at zero.")
    valid("Fhs.Static", "common_descent",
          z3.Implies(z3.And(x >= 0, y == x+1, a >= 0, b >= 0, z == y+1),
                     z3.And(x >= 0, x < y, y < z, z-x == 2)),
          kind="inductive", logic="QF_LIA",
          detail="The same designated coordinate decreases regardless of changes to all other coordinates.")
    ledger.prove_sat("Fhs.Static", "alternating_descent_mutant",
                     z3.And(x == 0, y == 1, x+1 == y, y-1 == x, a == 1, b == 0, a-1 == b, b+1 == a),
                     logic="QF_LIA", detail="Alternating which argument decreases admits the cycle (0,1) to (1,0).")
    valid("Fhs.Static", "product_partition",
          z3.Implies(z3.And(p > 0, a >= 0, b >= 0, a+b <= p, x > 0),
                     z3.And((a+b)*x == a*x + b*x, ((a+b)*x == p*x) == (a+b == p))),
          kind="inductive", logic="QF_NIA",
          detail="Adding a wildcard column multiplies disjoint covered volumes and the full volume by its arity.")
    valid("Fhs.Dependent", "higher_fresh_indices",
          z3.Implies(z3.And(x >= 0, y >= 0, a == x, b == y), a+b == x+y),
          logic="QF_LIA", detail="Independent instantiations of the same length-preserving local contract.")
    ledger.prove_sat("Fhs.Dependent", "higher_fixed_parameter_mutant",
                     z3.And(x >= 0, y >= 0, a == x, a != y),
                     logic="QF_LIA", detail="One length fixed at the first use cannot certify the second call.")


def decisions(ledger, tmp, compile_case):
    def accepted(source, error, *args):
        proc = compile_case(tmp, source, *(args or ("--repl-check",)))
        require(proc.returncode == 0 or error in proc.stderr, proc.stderr)
        return proc.returncode == 0

    def table(module, name, actual, expected, detail):
        require(len(actual) == len(expected) and len(actual) < 256, "invalid judgment table")
        key = z3.BitVec("choice_" + name, 8)
        observed = z3.Or(*[key == i for i, answer in enumerate(actual) if answer])
        spec = z3.Or(*[z3.And(key == i, answer) for i, answer in enumerate(expected)])
        ledger.prove_valid(module, name, z3.Implies(z3.ULT(key, len(actual)), observed == spec),
                           kind="bounded", detail=detail)

    (tmp / "Tag.hs").write_text("""module Tag (Side(..), Token(..), Width) where
data Side a = End | L a | R a
newtype Token (x :: Side Nat) = Mk Int
type family Width (x :: Side Nat) :: Nat where
  Width End = 0
  Width (L n) = n
  Width (R n) = n + 1
""")
    mismatch = "dependent index mismatch"
    labels = ["T.End", "(T.L 0)", "(T.R 0)", "(T.L 1)", "(T.R 1)"]
    actual, expected = [], []
    for i, left in enumerate(labels):
        for j, right in enumerate(labels):
            src = f"""import qualified Tag as T
convert :: T.Token {left} -> T.Token {right}
convert value = value
"""
            actual.append(accepted(src, mismatch))
            expected.append(i == j)
    table("Fhs.Rename", "payload_qualified", actual, expected,
          "All 25 cross-module identities of End, L and R at 0 and 1, without quotes.")
    inputs = ["Nothing", "(Just 0)", "(Just 3)", "('Just 3)"]
    checks = [accepted(f"""newtype Slot (v :: Maybe Nat) = Slot Int
f :: Slot {x} -> Slot (Just 3)
f t = t
""", mismatch) for x in inputs]
    table("Fhs.Parser", "payload_native", checks, [False, False, True, True],
          "Both spellings of Just 3 identify the same payload and remain distinct from Nothing and Just 0.")
    payload = """type family Wrap (n :: Nat) :: Maybe Nat where
  Wrap n = Just (n+1)
type family Value (p :: Maybe Nat) :: Nat where
  Value Nothing = 0
  Value (Just x) = x
"""
    ast = compile_case(tmp, payload, "--dump-ast")
    require(not ast.returncode, ast.stderr)
    markers = ["(p :: Maybe Nat)", "Wrap (n :: Nat) :: Maybe Nat", "(Just x)"]
    table("Fhs.Syntax", "payload_display", [part in ast.stdout for part in markers], [True]*3,
          "The parsed return kind, binder kind and payload argument survive display.")
    queries = [("Value Nothing", "0"), ("Value (Just 3)", "3"), ("Value (Wrap 7)", "8")]
    results = []
    for query, answer in queries:
        result = compile_case(tmp, payload, "--repl-kind=" + query)
        results.append(result.returncode == 0 and result.stdout.strip() == f"{query} :: Nat = {answer}")
    table("Fhs.Repl", "payload_normalization", results, [True]*3,
          "Directly evaluate a nullary, bare constructor application and a composed static call.")
    masks = []
    for mask in range(16):
        equations = [f"  Value {a} {b} = {k}" for k, (a, b) in enumerate(
            [(a, b) for a in ("False", "True") for b in ("False", "True")]) if mask & (1 << k)]
        if not equations:
            equations = ["  {}"]
        source = "type family Value (a :: Bool) (b :: Bool) :: Nat where\n" + "\n".join(equations)
        masks.append(accepted(source, "non-exhaustive type family equations"))
    table("Fhs.Static", "pattern_matrix", masks, [k == 15 for k in range(16)],
          "All subsets of the Bool-by-Bool pattern matrix.")
    actual, expected = [], []
    for arg in range(6):
        for truth in (True, False):
            for delta in (0, 1):
                value = 3*(arg//2) + (arg % 2)*(2 if truth else 1)
                actual.append(accepted(f"""type family Count (flag :: Bool) (n :: Nat) :: Nat where
  Count b 0 = 0
  Count True (k + 1) = 2 + Count False k
  Count False (k + 1) = 1 + Count True k
newtype T (x :: Nat) = T Int
f :: T (Count {truth} {arg}) -> T {value+delta}
f v = v
""", mismatch))
                expected.append(delta == 0)
    table("Fhs.Static", "second_descent", actual, expected,
          "24 judgments of an alternating second-argument recurrence against an independent closed form.")

    # The solver is independent of the implementation's elimination and finite splitting.
    x, y = z3.Ints("extension_n extension_m")
    cases = [
        ("", "(n+1)*m", "m*n + m", (x+1)*y, y*x+y, True),
        ("", "(n+1)*m", "m*n + n", (x+1)*y, y*x+x, True),
        ("", "(n+m)*(n+m)", "n*n + 2*n*m + m*m", (x+y)**2, x*x+2*x*y+y*y, True),
        ("", "m*n", "n", y*x, x, True),
        ("n*m == n*2", "m", "2", y, 2, x*y == x*2),
    ]
    for limit in range(5):
        cases.append((f"n <= {limit}", "n*n*n + 2*n", "3*n*n", x*x*x+2*x, 3*x*x, x <= limit))
    actual, expected = [], []
    for assumptions, left, right, a, b, context in cases:
        prefix = f"({assumptions}) => " if assumptions else ""
        actual.append(accepted(f"""newtype T (s :: Nat) = T Int
f :: {prefix}T n -> T m -> T ({left}) -> T ({right})
f _ _ t = t
""", mismatch))
        oracle = z3.Solver()
        oracle.set(timeout=3000)
        oracle.add(x >= 0, y >= 0, context, a != b)
        res = oracle.check()
        require(res != z3.unknown, "inconclusive integer oracle")
        expected.append(res == z3.unsat)
    table("Fhs.Dependent", "compiled_products", actual, expected,
          "Real polynomial judgments vs unbounded integer satisfiability, including zero and a cubic.")

    actual, expected = [], []
    for form in ("f", "g", "(\\v -> v)", "(\\v -> xs)"):
        for n in (2, 3):
            for m in (2, 3):
                actual.append(accepted(f"""import Data.Sized
use :: (forall (k :: Nat). Vec k Int -> Vec k Int) -> Vec {n} Int -> Vec {m} Int -> Int
use h a b = first (h a) + first (h b)
run :: Vec {n} Int -> Vec {m} Int -> Int
run xs ys =
  let f :: forall (s :: Nat). Vec s Int -> Vec s Int
      f v = v
      g :: Vec {n} Int -> Vec {n} Int
      g v = v
  in use {form} xs ys
""", mismatch))
                expected.append(form in ("f", "(\\v -> v)"))
    table("Fhs.Dependent", "rank_two_calls", actual, expected,
          "A rigid callback length excludes fixed arguments and captures even when both calls use length two.")


def run_extensions(ledger, auditor, tmp, compile_case, same_index_ir):
    laws(ledger)
    decisions(ledger, tmp, compile_case)
    source = """module Main where
newtype Slot (p :: Maybe Nat) = Mk Int
f :: (forall (n :: Nat). Slot (Just n) -> Slot (Just n)) -> Slot (Just (3*3)) -> Int
f g x = case g x of { Mk i -> i }
main :: IO ()
main = let keep :: Slot (Just n) -> Slot (Just n)
           keep x = x
       in printInt (f keep (Mk 27))
"""
    plain = source.replace("(p :: Maybe Nat)", "(n :: Nat)").replace("forall (n :: Nat). ", "")
    plain = plain.replace("(Just n)", "9").replace("(Just (3*3))", "9")
    for mode in ("O0", "O2"):
        a, b = [compile_ir(text, name="Main", flags=("-"+mode,))[0] for text in (source, plain)]
        same_index_ir(ledger, auditor, "IndexExtensions", "payload_erasure_" + mode, a, b,
                      "Payload, local scheme and universal callback vs the same program specialized at nine.")
