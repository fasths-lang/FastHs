"""Check two complete ledgers and their archived pre-solve SMT-LIB submissions."""
import argparse
import hashlib
import json
from pathlib import Path
import re
import sys

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "build/verify-python"))
import z3

# Only reorder operands of these built-in operations. In particular no
# floating point reassociation, branch permutation or renaming user inputs.
COMMUTATIVE = {
    z3.Z3_OP_EQ, z3.Z3_OP_AND, z3.Z3_OP_OR, z3.Z3_OP_XOR,
    z3.Z3_OP_ADD, z3.Z3_OP_MUL, z3.Z3_OP_BADD, z3.Z3_OP_BMUL,
    z3.Z3_OP_BAND, z3.Z3_OP_BOR, z3.Z3_OP_BXOR,
}


def check(condition, message):
    if not condition:
        raise ValueError(message)


def get_text(archive, sha):
    check(re.fullmatch("[0-9a-f]{64}", sha), "invalid SMT digest")
    raw = (archive / (sha + ".smt2")).read_bytes()
    check(hashlib.sha256(raw).hexdigest() == sha, "corrupt SMT archive " + sha)
    return raw.decode("utf-8")


def postorder(root):
    """Visit each application once. Some generated DAGs exceed Python's recursion limit."""
    done, pending = set(), [(root, False)]
    while pending:
        expr, visited = pending.pop()
        node = expr.get_id()
        if node in done:
            continue
        check(z3.is_app(expr), "unsupported binder in archived query")
        if visited:
            done.add(node)
            yield expr
        else:
            pending.append((expr, True))
            pending.extend((child, False) for child in expr.children())


def fresh(expr):
    # FreshConst("unwritten") models a distinct uninitialized SSA field.
    # Align in allocation order, preserving sorts, aliasing and multiplicity.
    result = {}
    for node in postorder(expr):
        if node.decl().kind() == z3.Z3_OP_UNINTERPRETED and z3.is_const(node):
            m = re.fullmatch(r"unwritten!(\d+)", str(node.decl().name()))
            if m:
                i = int(m[1])
                check(i not in result, "overloaded fresh variable")
                result[i] = node
    return [result[i] for i in sorted(result)]


def compare(left, right):
    ctx = z3.Context()
    def parse(text):
        assertions = z3.parse_smt2_string(text, ctx=ctx)
        check(len(assertions) == 1, "expected one submitted assertion")
        return assertions[0]

    a, b = parse(left), parse(right)
    lhs, rhs = fresh(a), fresh(b)
    check(len(lhs) == len(rhs), "different number of fresh variables")
    rename = []
    for x, y in zip(lhs, rhs):
        check(x.sort().eq(y.sort()), "different fresh variable sorts")
        if not x.eq(y):
            rename.append((y, x))
    if rename:
        b = z3.substitute(b, *rename)

    # Intern canonical nodes using the full Z3 declaration (including sort,
    # indices and literal value), preserving every noncommutative child index.
    # Checking only XOR is insufficient since ANY two UNSAT queries agree.
    intern, orders, operators = {}, {}, set()

    def canonical(root):
        numbers = {}
        for e in postorder(root):
            decl = e.decl()
            args = tuple(numbers[x.get_id()] for x in e.children())
            key = (decl.get_id(), tuple(sorted(args)) if decl.kind() in COMMUTATIVE else args)
            numbers[e.get_id()] = intern.setdefault(key, len(intern))
            if orders.setdefault(key, args) != args:
                operators.add(str(decl.name()))
        return numbers[root.get_id()]

    shape = canonical(a) == canonical(b)
    solver = z3.Solver(ctx=ctx)
    solver.set(timeout=30000)
    solver.add(z3.Xor(a, b))
    result = str(solver.check())
    return dict(renamed=len(rename), reordered=sorted(operators), same_structure=shape, xor=result)


def compare_reports(left, right, archive):
    for report in (left, right):
        check(report["status"] == "complete" and report["all_100_percent"] and not report["filtered_suites"],
              "incomplete verification")
        check(len(report["proofs"]) == report["proof_summary"]["total_queries"] > 0, "invalid query count")
    for key in ("audit", "source_sha256", "z3_version"):
        check(left[key] == right[key], "changed " + key)
    diffs, seen = [], set()
    for a, b in zip(left["proofs"], right["proofs"], strict=True):
        identity = a["module"], a["property"]
        check(identity not in seen, "duplicate query " + str(identity))
        seen.add(identity)
        check(a["status"] == "proven" and all(a[k] == b[k] for k in
              ("module", "property", "kind", "status", "result", "related_modules")),
              "changed obligation " + str(identity))
        h, j = a["smt_sha256"], b["smt_sha256"]
        first = get_text(archive, h)
        if h != j:
            diffs.append(dict(module=a["module"], property=a["property"], left=h, right=j,
                              **compare(first, get_text(archive, j))))
    return dict(source_files=len(left["source_sha256"]), queries=len(seen), identical=len(seen)-len(diffs),
                differences=diffs, passed=all(d["same_structure"] and d["xor"] == "unsat" for d in diffs))


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("left", type=Path)
    parser.add_argument("right", type=Path)
    parser.add_argument("--archive", type=Path, default=ROOT / "build/z3-goal/smt")
    args = parser.parse_args()
    review = compare_reports(json.loads(args.left.read_bytes()), json.loads(args.right.read_bytes()), args.archive)
    print(json.dumps(review, indent=2))
    sys.exit(int(not review["passed"]))
