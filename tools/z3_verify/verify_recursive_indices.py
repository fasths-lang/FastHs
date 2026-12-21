"""Structural promotion, termination certificates, Euclidean cuts and local generalization."""
import z3

from compiler_bridge import compile_ir
from proof import require


def laws(ledger):
    valid = ledger.prove_valid
    x, y, z, a, b, c, n, m, k = z3.Ints("ri_x ri_y ri_z ri_a ri_b ri_c ri_n ri_m ri_k")
    valid("Fhs.Static", "structural_rank",
          z3.Implies(z3.And(x >= 0, y >= 0, n == 1 + z3.If(x > y, x, y)),
                     z3.And(n > x, n > y, n >= 1)),
          logic="QF_LIA", kind="inductive", detail="Height decreases at either direct recursive child.")

    def desc(u, v):
        return z3.Or(u[0] > v[0], z3.And(u[0] == v[0], u[1] > v[1]),
                     z3.And(u[0] == v[0], u[1] == v[1], u[2] > v[2]))

    p, q, r = (x, y, z), (a, b, c), (n, m, k)
    valid("Fhs.Static", "lexicographic_cycles",
          z3.And(z3.Implies(z3.And(desc(p, q), desc(q, r)), desc(p, r)),
                 z3.Implies(desc(p, q), z3.Not(desc(q, p))),
                 z3.Implies(z3.And(x == a, y == b, z > c), desc(p, q))),
          logic="QF_LIA", kind="inductive",
          detail="Strict steps compose. On residual equalities, an acyclic function rank closes a cycle check.")
    valid("Fhs.Dependent", "positive_factor",
          z3.Implies(n > 0, z3.And((n*x == n*y) == (x == y), (n*x >= n*y) == (x >= y),
                                    z3.Implies(z3.And(n*x >= k, k > 0), x >= 1))),
          logic="QF_NIA", detail="Only positive factors preserve both directions of order and strictness.")
    valid("Fhs.Dependent", "euclidean_interval",
          z3.Implies(z3.And(n >= 0, k > 0, x >= 0, y >= 0, x < k, y < k,
                            n == k*a+x, n == k*b+y),
                     z3.And(a == b, a >= 0, x == y)),
          logic="QF_NIA", detail="The two defining rows uniquely determine a common nonnegative quotient and remainder.")
    valid("Fhs.Dependent", "euclidean_constant",
          z3.Implies(z3.And(k > 0, n >= 0, x >= 0, x < k),
                     z3.And((n*k+x)/k == n, (n*k+x) % k == x)),
          logic="QF_NIA", detail="Division of divisible monomials and a residual constant is exact.")
    valid("Fhs.Dependent", "recursive_local_induction",
          z3.Implies(z3.And(n >= 0, a == n, b == a, c == b, x == n),
                     z3.If(m <= 0, x, c) == n), kind="inductive", logic="QF_LIA",
          detail="A terminating branch preserves its rigid input index if every recursive use preserves its own input.")
    ledger.prove_sat("Fhs.Dependent", "local_capture_mutant",
                     z3.And(n >= 0, m >= 0, n != m, x == n, x != m),
                     logic="QF_LIA", detail="A captured length cannot implement a fresh universal length.")


def decisions(ledger, tmp, compile_case):
    def table(module, name, rows, detail):
        require(0 < len(rows) < 256, "invalid decision matrix")
        key = z3.BitVec("ri_" + name, 8)
        actual = z3.Or(*[key == i for i, (yes, _) in enumerate(rows) if yes])
        expected = z3.Or(*[key == i for i, (_, yes) in enumerate(rows) if yes])
        ledger.prove_valid(module, name, actual == expected, kind="bounded", detail=detail)

    def accepted(source, error="dependent index mismatch"):
        result = compile_case(tmp, source, "--repl-check")
        require(not result.returncode or error in result.stderr, result.stderr)
        return not result.returncode

    (tmp / "Branches.hs").write_text("""module Branches (Tree(..), Mark(..)) where
data Tree a = Leaf a | Fork (Tree a) a (Tree a)
newtype Mark (t :: Tree Nat) = Mark Int
""")
    nodes = ["(B.Leaf 0)", "(B.Leaf 1)", "(B.Fork (B.Leaf 0) 2 (B.Leaf 1))",
             "(B.Fork (B.Leaf 1) 2 (B.Leaf 0))", "(B.Fork (B.Leaf 0) 3 (B.Leaf 1))"]
    tree_rows = [(accepted(f"""import qualified Branches as B
f :: B.Mark {a} -> B.Mark {b}
f x = x
"""), a == b) for a in nodes for b in nodes]
    table("Fhs.Rename", "qualified_recursive_fields", tree_rows,
          "Cross-module ordered field identity over five different trees, including exchanged children.")
    source = """type family Sum (s :: [Nat]) :: Nat where
  Sum [] = 0
  Sum (x : xs) = x + Sum xs
type family Steps (m :: Nat) (n :: Nat) :: Nat where
  Steps 0 0 = 0
  Steps 0 (j + 1) = 1 + Steps 0 j
  Steps (i + 1) j = 1 + Steps i (j + 1)
"""
    ast = compile_case(tmp, source, "--dump-ast")
    require(ast.returncode == 0, ast.stderr)
    table("Fhs.Syntax", "recursive_display",
          [(s in ast.stdout, True) for s in ("Sum (s :: [Nat])", "(x : xs)", "Sum []")],
          "Bracketed kind, cons pattern and empty list round-trip through the declaration display.")
    lists = [("[]", 0), ("[7]", 7), ("[1,2,3]", 6), ("(1 : 2 : [3])", 6)]
    table("Fhs.Parser", "list_syntax", [(accepted(source + f"""newtype T (n :: Nat) = T Int
f :: T (Sum {xs}) -> T {n+d}
f x = x
"""), d == 0) for xs, n in lists for d in (0, 1)], "Literal, singleton and right-associative list spines.")
    queries = [("Sum", "[Nat] -> Nat")] + [(f"Steps {i} {j}", f"Nat = {2*i+j}") for i in range(4) for j in range(3)]
    table("Fhs.Repl", "lexicographic_queries",
          [(compile_case(tmp, source, "--repl-kind=" + s).stdout.strip() == f"{s} :: {answer}", True)
           for s, answer in queries], "Lexicographic recurrence in the REPL against its independent closed form.")
    calls = []
    for a in ("k", "(k+1)", "(k+2)"):
        for b in ("j", "(j+1)", "(j+2)"):
            actual = accepted(f"""type family F (n :: Nat) :: Nat where
  F 0 = 0
  F (k+1) = G {a}
type family G (n :: Nat) :: Nat where
  G 0 = 0
  G (j+1) = F {b}
""", "mutually recursive type families")
            calls.append((actual, a != "(k+2)" and b != "(j+2)" and (a == "k" or b == "j")))
    table("Fhs.Static", "certified_mutual_calls", calls,
          "All nine decrease, preserve and increase combinations on the two edges of a mutual cycle.")

    x, y, z = z3.Ints("oracle_n oracle_m oracle_k")
    judgments = []
    cases = [("n > 0, n*m == k*n", "m", "k", z3.And(x > 0, x*y == z*x), y == z),
             ("n >= 0, n*m == k*n", "m", "k", z3.And(x >= 0, x*y == z*x), y == z),
             ("n > 0, n*n*m == k*n*n", "m", "k", z3.And(x > 0, x*x*y == z*x*x), y == z)]
    for d in (1, 2, 3, 7, 128):
        cases += [("", f"n/{d}*{d}+n%{d}", "n", True, (x/d)*d+x%d == x),
                  ("", f"n/{d}*{d}", "n", True, (x/d)*d == x),
                  (f"n % {d} == 0", f"n/{d}*{d}", "n", x % d == 0, (x/d)*d == x)]
    for hi in (1000, 1001, 1002):
        cases.append((f"1000 <= n, n <= {hi}", "n*n+1001000", "2001*n",
                      z3.And(x >= 1000, x <= hi), x*x+1001000 == 2001*x))
    for pred, a, b, assumptions, eq in cases:
        prefix = f"({pred}) => " if pred else ""
        answer = accepted(f"""newtype T (s :: Nat) = Mk Int
f :: {prefix}T n -> T m -> T k -> T ({a}) -> T ({b})
f _ _ _ v = v
""")
        solver = z3.Solver()
        solver.set(timeout=5000)
        solver.add(x >= 0, y >= 0, z >= 0, assumptions, z3.Not(eq))
        result = solver.check()
        require(result != z3.unknown, "inconclusive integer oracle")
        judgments.append((answer, result == z3.unsat))
    table("Fhs.Dependent", "compiled_euclidean", judgments,
          "Independent integer oracle for products, large narrow ranges and Euclidean identities.")
    callbacks = []
    for rec in (True, False):
        for capture in (True, False):
            for arg in ("x", "y"):
                body = "x" if capture else "v"
                local = (f"""go :: Int -> Vec t Int -> Vec t Int
      go i v = if i == 0 then {body} else go (i-1) v""" if rec else
                         f"""go v = const {body} (Data.Sized.map (+1) v)""")
                call = "(go 2)" if rec else "go"
                callbacks.append((accepted(f"""import Data.Sized
apply :: (forall (n :: Nat). Vec n Int -> Vec n Int) -> Vec k Int -> Int
apply f xs = sizeInt (sizeOf (f xs))
run :: Vec 2 Int -> Vec 3 Int -> Int
run x y =
  let {local}
  in apply {call} {arg}
"""), not capture))
    table("Fhs.Dependent", "compiled_recursive_locals", callbacks,
          "Explicit recursive and inferred local callbacks, with both fresh and captured result lengths.")


def erasure(ledger, auditor, same_index_ir):
    program = """module Main where
newtype V (xs :: [Nat]) = Wrap Int
get :: V [4,5] -> Int
get (Wrap i) = i
main :: IO ()
main = let loop :: Int -> V xs -> V xs
           loop n v = if n == 0 then v else loop (n-1) v
       in printInt (get (loop 2 (Wrap 31)))
"""
    flat = program.replace("(xs :: [Nat])", "(xs :: Nat)").replace("V [4,5]", "V 9")
    for opt in ("O0", "O2"):
        a, b = [compile_ir(s, name="Main", flags=("-"+opt,))[0] for s in (program, flat)]
        same_index_ir(ledger, auditor, "Structure", "structure_erasure_" + opt, a, b,
                      "A recursive local function over lists has the same LLVM as its scalar-index counterpart.")
