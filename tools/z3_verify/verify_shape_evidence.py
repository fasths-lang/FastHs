"""Checked projection, static pattern and sparse/media call-site obligations."""
import re

import z3

from compiler_bridge import ROOT, compile_ir
from ir_safety import parse_module, verify_ir_safety
from proof import require
from symexec import SymbolicExecutor


def tag_zero(ir, name):
    body = re.search(rf"^define [^\n]*@{name}\(.*?^}}", ir, re.M | re.S)[0]
    tag = re.search(r"store (i8|i64) [01], ptr %out\b", body)[1]
    require(tag in ("i8", "i64"), "unexpected Maybe layout")
    return z3.BitVecVal(0, int(tag[1:]))


def length(span):
    return z3.If(span < 0, -(span >> 1), span >> 1)


def media(ir, fast, op):
    """Compare both wrappers with the full call trace on arbitrary input bytes."""
    raw, stride, mode = {"over": ("overRGBA", 4, 3), "mix": ("mixPCM16", 2, 1)}[op]
    module = parse_module(ir)
    n, m, size = z3.BitVecs(f"{op}_n {op}_m {op}_size", 64)
    out, left, right, result = [("ptr", -i, ()) for i in range(1, 5)]
    guard = z3.And(n == m, z3.SRem(n, stride) == 0)

    def execute(typed):
        events = []

        def kernel(args, mem, path):
            dst, *inputs = args
            require(dst[0] == "ptr" and dst[2] == (), "unexpected media destination")
            events.append((path, inputs))
            mem[dst[1]] = result, size
            return z3.BoolVal(True), None, mem

        ex = SymbolicExecutor(module, external_models={"fast_rt_media_kernel": kernel})
        checked = ex.find_function("Data_Media_" + raw)
        name = ex.find_function("Data_Media_Sized_" + op) if typed else checked
        zero = tag_zero(ir, name)
        ok, _, cut, mem = ex.call(name, [out, (left, n), (right, m)], mem={-1: (zero, (left, n))})
        direct = typed and fast
        require((checked in ex.visited) != direct and len(events) == 1, "unexpected media call graph")
        path, (code, x, a, y, b) = events[0]
        tag, (ptr, count) = mem[-1]
        taken = z3.BoolVal(True) if direct else guard
        return z3.And(ok, z3.Not(cut), path == taken, tag == z3.If(taken, zero+1, zero),
                      z3.Implies(taken, z3.And(code == mode, ex._ptr_eq(x, left), a == n,
                                               ex._ptr_eq(y, right), b == m,
                                               ex._ptr_eq(ptr, result), count == size)))

    return z3.And(execute(False), execute(True))


def sparse(ir, fast):
    """Keep the raw mismatch path and the typed result recheck, even for a bad worker result."""
    module = parse_module(ir)
    m, n, runs, p, q, v, sx, sy = z3.BitVecs("csr_m csr_n csr_runs csr_p csr_q csr_v csr_x csr_y", 64)
    out, a, b, c, x, y = [("ptr", -i, ()) for i in range(1, 7)]
    matrix = (m, n, runs, (a, p), (b, q), (c, v))
    vector = x, sx

    def execute(typed):
        events = []
        ex = SymbolicExecutor(module)
        worker = ex.find_function("Numeric_Sparse_multiplyMatched")
        raw = ex.find_function("Numeric_Sparse_multiplyVector")
        name = ex.find_function("Numeric_Sparse_Sized_spmv") if typed else raw
        zero = tag_zero(ir, ex.find_function("Data_Sized_fromVector") if typed else name)
        worker_zero = tag_zero(ir, worker)
        # The all-pass pipeline can propagate this tag across the call.
        # Check every returning block of the actual private worker before
        # abstracting its numeric result by an arbitrary pointer and span.
        exits = [block for block in ex.functions[worker].blocks.values() if block[-1] == "ret void"]
        require(exits, "missing sparse worker returns")
        for block in exits:
            require(re.fullmatch(rf"store i{worker_zero.size()} 1, ptr %out "
                                 r"(%\w+) = getelementptr inbounds %\w+, ptr %out, i32 0, i32 1 "
                                 r"store %fast.list %\w+, ptr \1 ret void", " ".join(block[-4:])),
                    "unexpected sparse worker return")

        def matched(args, mem, path):
            dst, actual, vec = args
            require(dst[0] == "ptr" and dst[2] == (), "unexpected CSR destination")
            events.append((path, actual, vec))
            mem[dst[1]] = worker_zero+1, (y, sy)
            return z3.BoolVal(True), None, mem

        ex.external_models[worker] = matched
        ok, _, cut, mem = ex.call(name, [out, matrix, vector], mem={-1: (zero, vector)})
        direct = typed and fast
        require((raw in ex.visited) != direct and len(events) == 1, "unexpected CSR call graph")
        path, actual, vec = events[0]
        tag, (ptr, count) = mem[-1]
        called = z3.BoolVal(True) if direct else n == length(sx)
        success = z3.And(called, length(sy) == m) if typed else called
        same = [u == w for u, w in zip(actual[:3], matrix[:3], strict=True)]
        for (u, s), (w, t) in zip((*actual[3:], vec), (*matrix[3:], vector), strict=True):
            same.extend([ex._ptr_eq(u, w), s == t])
        return z3.Implies(m >= 0, z3.And(ok, z3.Not(cut), path == called,
                                        z3.Implies(called, z3.And(*same)),
                                        tag == z3.If(success, zero+1, zero),
                                        z3.Implies(success, z3.And(ex._ptr_eq(ptr, y), count == sy))))

    return z3.And(execute(False), execute(True))


def projections(ir, dense):
    ex = SymbolicExecutor(parse_module(ir))
    m, n, r, s, t, u = z3.BitVecs("proj_m proj_n proj_r proj_s proj_t proj_u", 64)
    view = (("ptr", -1, ()), s)
    csr = (m, n, r, view, (("ptr", -2, ()), t), (("ptr", -3, ()), u))
    checks = []

    def check(name, data, expected):
        ok, result, cut, _ = ex.call(ex.find_function(name), [data])
        checks.append(z3.And(z3.Not(cut), ok == (expected >= 0), z3.Implies(ok, result == expected)))

    if dense:
        check("Data_Matrix_Sized_rows", (m, n, view), m)
        check("Data_Matrix_Sized_columns", (m, n, view), n)
    else:
        check("Numeric_Sparse_Sized_rows", csr, m)
        check("Numeric_Sparse_Sized_columns", csr, n)
        check("Numeric_Sparse_Sized_stored", csr, length(u))
        check("Data_Media_Sized_pixels", view, s / 4)
        check("Data_Media_Sized_samples", view, s / 2)
    return z3.And(*checks)


def laws(ledger):
    valid = ledger.prove_valid
    n, m, x, y, i, j, a, b, k = z3.Ints("sh_n sh_m sh_x sh_y sh_i sh_j sh_a sh_b sh_k")
    valid("Fhs.Dependent", "projected_rows",
          z3.Implies(z3.And(a > 0, b > 0, a*x+n >= 0, m-b*x >= 0),
                     z3.And(b*(a*x+n)+a*(m-b*x) == b*n+a*m, b*n+a*m >= 0)),
          logic="QF_NIA", kind="inductive",
          detail="Any integral witness survives positive combination eliminating one column.")
    valid("Fhs.Dependent", "projected_window",
          z3.Implies(z3.And(n == m, 2000 <= n+m, n+m <= 2002),
                     z3.And(z3.Or(n == 1000, n == 1001), n*n+1001000 == 2001*n)),
          logic="QF_NIA", detail="The projected integer split covers both roots of the client identity.")
    valid("Fhs.Dependent", "failed_ordered_equality",
          z3.Implies(z3.And(x <= y, x != y), y-x-1 >= 0),
          logic="QF_LIA", detail="Only an established weak order orients the failed comparison.")
    valid("Fhs.Dependent", "stable_size_arithmetic",
          z3.Implies(z3.And(n >= 0, m >= 0, x == n, y == m),
                     z3.And(z3.Implies(x+y < 2**63, z3.And(x+y == n+m, x+y >= 0)),
                            z3.Implies(x*y < 2**63, z3.And(x*y == n*m, x*y >= 0)))),
          logic="QF_NIA", kind="inductive",
          detail="Checked addition and multiplication on exact witnesses preserve the static expression on return.")
    ledger.prove_sat("Fhs.Dependent", "unordered_inequality_mutant",
                     z3.And(n >= 0, m >= 0, n != m, n == 0), logic="QF_LIA",
                     detail="Inequality alone cannot justify reading the first element of the left vector.")

    # A row tests an additional constructor of arity a. The child cylinders
    # have equal positive mass. Disjoint union preserves exact coverage.
    valid("Fhs.Static", "nested_partition",
          z3.Implies(z3.And(a > 0, b > 0, x > 0, y == a*x, k == b*y, i >= 0, i <= a),
                     z3.And(b*a*x == k, (i*x == y) == (i == a), (a-i)*x >= 0)),
          kind="inductive", logic="QF_NIA",
          detail="Refining a pattern cylinder partitions its weight. Missing any branch leaves positive mass.")
    valid("Fhs.Static", "nested_rank",
          z3.Implies(z3.And(x > y, y > n, n >= 0), z3.And(x > n, x >= 2)),
          kind="inductive", logic="QF_LIA", detail="A strict descendant remains smaller across a constructor path.")
    valid("Fhs.Static", "invariant_stride",
          z3.And(b + 0*x == b, z3.Implies(y == b+i*x, y+x == b+(i+1)*x)),
          kind="inductive", logic="QF_NIA",
          detail="With other arguments fixed, induction works in any counter column and on either side of addition.")
    ledger.prove_sat("Fhs.Static", "variable_stride_mutant",
                     z3.And(n == 2, x > 0, 0*x+1*x != n*x), logic="QF_NIA",
                     detail="A counter-dependent stride cannot be treated as invariant.")

    valid("Data.Sized", "append_partition",
          z3.Implies(z3.And(n >= 0, m >= 0, n+m < 2**63, i >= 0, i < n+m),
                     z3.And(z3.Xor(i < n, z3.And(i-n >= 0, i-n < m)), z3.If(i < n, i, n+(i-n)) == i)),
          logic="QF_LIA", detail="The two append branches cover precisely one valid logical view offset.")
    valid("Data.Matrix.Sized", "mulvec_step",
          z3.Implies(z3.And(i >= 0, i < m, j >= 0, j < n, 8*m*n < 2**63),
                     z3.And(j+1 <= n, i+1 <= m, i*n+j >= 0, 8*(i*n+j+1) <= 8*m*n)),
          logic="QF_NIA", kind="inductive", detail="A dot step stays in the row and the input. Empty rows take no step.")
    valid("Numeric.Sparse", "transpose_cursor",
          z3.Implies(z3.And(x >= 0, x <= y, y <= n, n < 2**63, i >= 0, i < y-x, k == x+i),
                     z3.And(k >= x, k < y, k < n, x+(i+1) == k+1, k+1 <= y,
                            z3.Implies(z3.And(j >= y, j < n), k < j))),
          kind="inductive", logic="QF_LIA",
          detail="Within each exclusive prefix interval, scatter advances once per retained entry, without aliasing.")
    valid("Numeric.Sparse", "transpose_prefix",
          z3.Implies(z3.And(i >= 0, i <= n, n < 2**63, x >= 0, x <= i, a >= 0, a <= n-i),
                     z3.And(x <= x+a, x+a <= i+a, x+a <= n, x+a < 2**63)),
          logic="QF_LIA", kind="inductive",
          detail="Summing retained counts across disjoint columns never exceeds input storage.")
    ledger.prove_sat("Numeric.Sparse.Sized", "transpose_count_mutant",
                     z3.And(n == 2, m == 1, x == n-m, x != n), logic="QF_LIA",
                     detail="A single explicit zero changes the count returned by the transpose.")

    for stride in (2, 4):
        valid("Fhs.MirBounds", f"media_guard_{stride}",
              z3.Implies(z3.And(n >= 0, x >= 0, y >= 0, x < 2**63, y < 2**63,
                                x / stride == n, y / stride == n, x % stride == 0, y % stride == 0),
                         z3.And(x == y, x % stride == 0, x == stride*n)),
              logic="QF_LIA", detail="Two validated equal-unit byte strings satisfy the entire raw guard.")
    span, count = z3.BitVecs("sh_span sh_count", 64)
    valid("Fhs.MirBounds", "spmv_guard",
          z3.Implies(z3.And(n == x, x == y, n >= 0), z3.Not(n != y)), logic="QF_LIA",
          detail="The CSR column projection and vector length share the same static width.")
    valid("Fhs.MirBounds", "spmv_signed_span",
          z3.Implies(z3.And(count >= 0, z3.Or(span >> 1 == count, span >> 1 == -count)),
                     length(span) == count),
          detail="Reversed packed input is admitted under exactly the same width contract.")
    ledger.prove_sat("Fhs.MirBounds", "spmv_output_mutant",
                     z3.And(m > 0, n == x, y >= 0, y != m), logic="QF_LIA",
                     detail="A valid input width supplies no independent guarantee about the output span.")


def decisions(ledger, tmp, compile_case):
    def accepted(source, *errors):
        result = compile_case(tmp, source, "--repl-check")
        require(not result.returncode or any(s in result.stderr for s in errors), result.stderr)
        return not result.returncode

    def compare(module, name, rows, detail):
        require(0 < len(rows) < 256 and any(x for x, _ in rows) and any(not x for x, _ in rows),
                "need both accepted and rejected probes")
        key = z3.BitVec("shape_" + name, 8)
        actual = z3.Or(*[key == i for i, (ok, _) in enumerate(rows) if ok])
        expected = z3.Or(*[key == i for i, (_, ok) in enumerate(rows) if ok])
        ledger.prove_valid(module, name, actual == expected, kind="bounded", detail=detail)

    rows = []
    patterns = ("Nothing", "(Just Nothing)", "(Just (Just x))", "(Just y)", "z")
    for mask in range(1, 1 << len(patterns)):
        source = "type family F (t :: Maybe (Maybe Nat)) :: Nat where\n"
        counts = [0, 0, 0]
        for i, covers in enumerate(((0,), (1,), (2,), (1, 2), (0, 1, 2))):
            if mask & (1 << i):
                source += f"  F {patterns[i]} = {i}\n"
                for j in covers:
                    counts[j] += 1
        rows.append((accepted(source, "overlapping type family", "non-exhaustive type family"), counts == [1]*3))
    compare("Fhs.Static", "compiled_nested_patterns", rows,
            "All nonempty subsets of five nested patterns compared to explicit single coverage of each leaf.")
    rows = []
    for stride in ("x", "2*x+1", "x*x", "x%3", "x/2"):
        for delta in (0, 1):
            source = f"""type family F (w :: Nat) (h :: Nat) (b :: Nat) :: Nat where
  F x 0 z = z
  F x (k+1) z = F x k z + ({stride})
newtype T (n :: Nat) = T Int
f :: T (F x h b) -> T (b+h*({stride})+{delta})
f t = t
"""
            rows.append((accepted(source, "dependent index mismatch"), delta == 0))
    compare("Fhs.Static", "compiled_strides", rows,
            "Non-leading counter with invariant strides, both exact and shifted conclusions.")
    rows = []
    for lo, hi in ((1998, 2002), (1999, 2001), (2000, 2002), (2000, 2003), (2000, 2004), (2001, 2003)):
        source = f"""newtype T (n :: Nat) = T Int
f :: ({lo} <= n+m, n+m <= {hi}, n == m) => T n -> T m -> T (n*n+1001000) -> T (2001*n)
f _ _ t = t
"""
        n, m = z3.Ints("prj_n prj_m")
        solver = z3.SolverFor("QF_NIA")
        solver.add(n >= 0, m >= 0, lo <= n+m, n+m <= hi, n == m, n*n+1001000 != 2001*n)
        result = solver.check()
        require(result != z3.unknown, "inconclusive projection reference")
        rows.append((accepted(source, "dependent index mismatch"), result == z3.unsat))
    compare("Fhs.Dependent", "compiled_projection", rows,
            "Real compiler against independent unbounded integer solving for six joint intervals.")
    rows = []
    for guard, ok in (("not (eqSize (sizeOf xs) 0)", True), ("eqSize (sizeOf xs) 0", False),
                      ("ltSize 0 (sizeOf xs * 2)", True), ("ltSize 0 (sizeOf xs + 2)", False),
                      ("not (eqSize (sizeOf xs) (sizeOf ys))", False),
                      ("leSize (sizeOf ys) (sizeOf xs) && not (eqSize (sizeOf xs) (sizeOf ys))", True)):
        rows.append((accepted(f"""import Data.Sized
f :: Vec n Int -> Vec m Int -> Int
f xs ys = if {guard} then first xs else 0
""", "cannot prove index constraint"), ok))
    compare("Fhs.Dependent", "compiled_guard_evidence", rows,
            "Guarded first requires a strict bound in the right direction, including computed Size witnesses.")


def translations(ledger, auditor):
    for mode in ("none", "bounds", "all", "default"):
        flags = ("-O2",) if mode == "default" else ("-O0", "--mir-passes=" + mode)

        def compile_fixture(name):
            source = (ROOT / f"tests/ok/dependent_{name}.hs").read_text()
            ir, _ = compile_ir(source, name="Main", flags=flags)
            auditor.record_ir(f"ShapeTV_{name}_{mode}", ir, verify_ir_safety(ir, require_main=True))
            return ir

        ir = compile_fixture("shaped")
        dense = compile_fixture("dimensions")
        ledger.prove_valid("Fhs.Dependent", "shape_projections_" + mode,
                           z3.And(projections(ir, False), projections(dense, True)),
                           kind="translation_validation",
                           detail="Symbolic execution of the installed dense, sparse and media witness projections.")
        fast = mode != "none"
        claims = {"over": media(ir, fast, "over"), "mix": media(ir, fast, "mix"), "spmv": sparse(ir, fast)}
        if not fast:
            baseline = claims
            continue
        for name, claim in claims.items():
            ledger.prove_valid("Fhs.MirBounds", f"TV_bounds_{name}_{mode}", z3.And(baseline[name], claim),
                               kind="translation_validation",
                               detail=f"Actual baseline and {mode} LLVM agree on the indexed domain for {name}. "
                                      "Verify raw guards too, with distinct input pointers and arbitrary result spans.")
