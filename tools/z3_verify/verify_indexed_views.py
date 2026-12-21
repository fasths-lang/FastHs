"""Compare checked and optimized LLVM workers under the same index contracts."""
import re
import z3
from compiler_bridge import ROOT, compile_ir
from ir_safety import parse_module, verify_ir_safety
from proof import require
from symexec import SymbolicExecutor


def laws(ledger):
    m, n, i, j = z3.Ints("view_rows view_cols view_row view_col")
    limit = 2**63 - 1
    valid = ledger.prove_valid
    valid("Fhs.MirBounds", "index_slice_guard",
          z3.Implies(z3.And(0 <= i, 0 <= j, i+j <= n, n <= limit),
                     z3.And(i <= n, 0 <= n-i, n-i <= limit, j <= n-i, i+j <= limit)),
          logic="QF_LIA", detail="A valid slice, including the empty suffix, cannot take the error branch.")
    valid("Fhs.MirBounds", "index_matrix_guard",
          z3.Implies(z3.And(i >= 0, i < m, j >= 0, j < n, 8*m*n <= limit),
                     z3.And(0 <= i*n, i*n <= i*n+j, 8*(i*n+j)+8 <= 8*m*n,
                            8*(i*n+j) <= limit)),
          logic="QF_NIA", detail="Row-major multiplication, addition and byte offsets fit a valid matrix.")
    valid("Fhs.MirBounds", "index_fold_step",
          z3.Implies(z3.And(n >= 0, n == m, m <= limit, 0 <= i, i < n),
                     z3.And(i < m, i+1 <= n, i < i+1, i+1 <= limit, m-i-1 < m-i)),
          kind="inductive", logic="QF_LIA",
          detail="From zero the same Fin addresses both views and the remaining length decreases.")
    ledger.prove_sat("Fhs.MirBounds", "index_matrix_swapped_mutant",
                     z3.And(i >= 0, i < m, j >= 0, j < n, j >= m, m == 2, n == 3),
                     logic="QF_LIA", detail="A column is not a valid row witness for a rectangular matrix.")


def views(ir, fast):
    """Execute through the wrapper and the raw entry. Keep helpers opaque
    and check their *entire* call tuple, its path and the returned value.
    """
    span, off, length, rows, cols, size, bits, out = z3.BitVecs(
        "v_span v_off v_length v_rows v_cols v_bytes v_bits v_slice_out", 64)
    base, result = ("ptr", -1, ()), ("ptr", -2, ())
    count = z3.If(span < 0, -(span >> 1), span >> 1)
    fits = z3.And(off >= 0, length >= 0,
                  z3.ULE(z3.ZeroExt(1, off) + z3.ZeroExt(1, length), z3.ZeroExt(1, count)))
    in_matrix = z3.And(off >= 0, off < rows, length >= 0, length < cols)
    module = parse_module(ir)

    def check(matrix, typed):
        events = []
        contract = in_matrix if matrix else fits
        suffix = ("Data_Matrix_" if matrix else "Data_") + ("Sized_" if typed else "")
        name = suffix + ("at" if matrix else "slice" if typed else "Vector_slice")
        args = [(rows, cols, (base, size)), off, length] if matrix else [off, length, (base, span)]

        def helper(actual, mem, path):
            events.append((path, actual))
            return z3.BoolVal(True), bits if matrix else (result, out), mem

        symbol = "fast_rt_binary_read" if matrix else "fh_list_slice"
        ex = SymbolicExecutor(module, external_models={symbol: helper})
        ok, value, cut, _ = ex.call(ex.find_function(name), args)
        require(len(events) == 1, "missing or duplicated access in " + name)
        path, actual = events[0]
        expected_path = z3.BoolVal(True) if fast and typed else contract
        if matrix:
            ptr, byte_count, address, width = actual
            same = z3.And(ex._ptr_eq(ptr, base), byte_count == size,
                          address == (off*cols + length)*8, width == 8,
                          value == z3.fpBVToFP(bits, z3.Float64()))
        else:
            (ptr, encoding), start, k, stride = actual
            require(stride == ("sizeof", "i64"), "wrong slice element width")
            same = z3.And(ex._ptr_eq(ptr, base), encoding == span, start == off, k == length,
                          ex._ptr_eq(value[0], result), value[1] == out)
        return z3.And(z3.Not(cut), path == expected_path, ok == expected_path,
                      z3.Implies(contract, same))

    return [z3.And(check(matrix, False), check(matrix, True)) for matrix in (False, True)]


def loop_step(ir, worker, fast, *, reduction=False, extremum=None):
    """Cut the actual back edge after one iteration and expose its next state.
    Open the loop counter at the header (constant-propagated entry is zero).
    Abstract each memory cell only after recording the view, position and stride.
    """
    name = re.search(r"@(\w+)\(", worker)[1]
    params = re.findall(r"(%fast.list|i64) %p_(arg_\d+)", worker.splitlines()[0])
    arity = len(params) - 2
    require(arity in (1, 2) and [ty for ty, _ in params] == ["%fast.list"]*arity + ["i64"]*2,
            "unexpected fold arguments")
    index = params[-2][1]
    header = re.findall(r"  br label %(loop_head_\d+)\n", worker)
    require(len(header) == 2 and header[0] == header[1], "not a single loop")
    entry = f"  br label %{header[0]}\n"
    start, body = worker.split(entry, 1)
    init = f"store i64 %p_{index}, ptr %slot_lp_{index}"
    start = start.replace(f"store i64 0, ptr %slot_lp_{index}", init)
    require(start.count(init) == 1, "unexpected counter initialization")
    projection = "".join(f"  %next{a} = load {ty}, ptr %slot_lp_{arg}\n"
                         for a, (ty, arg) in enumerate(params))
    actuals = ", ".join(f"{ty} %next{a}" for a, (ty, _) in enumerate(params))
    projection += f"  call void @loop_step({actuals})\n  ret i64 %next{arity+1}\n"
    projected = start + entry + body.replace(entry, projection)
    events, edges = [], []
    i, acc, x, y, left, right = z3.BitVecs("vf_i vf_acc vf_x vf_y vf_left vf_right", 64)
    views = [(("ptr", -10, ()), left), (("ptr", -11, ()), right)][:arity]
    count = lambda s: z3.If(s < 0, -(s >> 1), s >> 1)
    n = count(left)
    step = i < n
    domain = z3.And(i >= 0, i <= n, count(right) == n)
    require(not reduction or arity == 1, "expected one Int input")
    if extremum in (3, 4, 5):
        require(arity == 1, "expected a single packed bit fold")
        answer = {3: acc ^ x, 4: acc | x, 5: acc & x}[extremum]
    elif extremum is not None:
        require(arity == 1 and extremum in (1, 2), "expected a signed minimum or maximum")
        answer = z3.If(x < acc if extremum == 1 else x > acc, x, acc)
    else:
        answer = acc + x*y if arity == 2 else acc + x if reduction else acc + x + i

    def read(args, mem, path):
        require(args[2] == ("sizeof", "i64") and len(events) < arity, "bad fold access")
        slot = -20-len(events)
        mem[slot] = (x, y)[len(events)]
        events.append((path, args))
        return z3.BoolVal(True), ("ptr", slot, ()), mem

    def edge(args, mem, path):
        edges.append((path, args))
        return z3.BoolVal(True), None, mem

    load = "fh_packed_known" if fast else "fh_packed_at"
    ex = SymbolicExecutor(parse_module(ir.replace(worker, projected)),
                          external_models={load: read, "loop_step": edge})
    ok, ret, cut, _ = ex.call(name, views + [i, acc])
    require(len(events) == arity and len(edges) == 1, "incomplete fold trace")
    edge_path, state = edges[0]
    claims = [ok, z3.Not(cut), edge_path == step, ret == z3.If(step, answer, acc),
              z3.Implies(step, z3.And(state[-1] == answer, state[-2] == i+1))]
    for (base, span), (path, ((ptr, actual), pos, _)), (p, s) in zip(
            views, events, state[:-2], strict=True):
        claims.extend([path == step, z3.Implies(step, z3.And(
            ex._ptr_eq(base, ptr), span == actual, i == pos, z3.ULT(pos, count(actual)),
            ex._ptr_eq(p, base), s == span))])
    return arity, z3.Implies(domain, z3.And(*claims))


def fold(ir, fast):
    workers = [f for f in re.findall(r"^define internal fastcc .*?^}", ir, re.S | re.M)
               if "loop_head_" in f and "_Data_Sized_finFor(" in f]
    steps = [loop_step(ir, f, fast) for f in workers]
    require(sorted(n for n, _ in steps) == [1, 2], "missing one- or two-view fold")
    return z3.And(*[th for _, th in steps])


def translations(ledger, auditor, projected_load):
    src = (ROOT / "tests/ok/dependent_views.hs").read_text()
    modes = ["none", "bounds", "all", "default"]
    for mode in modes:
        flags = ("-O2",) if mode == "default" else ("-O0", "--mir-passes=" + mode)
        ir, _ = compile_ir(src, name="Main", flags=flags)
        auditor.record_ir("ViewTV_" + mode, ir, verify_ir_safety(ir, require_main=True))
        fast = mode != "none"
        current = views(ir, fast) + [fold(ir, fast)]
        helpers = re.findall(r"^define internal ptr @fh_packed_(?:at|known)\(.*?^}", ir, re.S | re.M)
        if not fast:
            require(len(helpers) == 2, "missing packed helpers")
            s, i = z3.BitVecs("vf_encoding vf_pos", 64)
            allowed, distance = projected_load(ir, False, s, i)
            count = z3.If(s < 0, -(s >> 1), s >> 1)
            ledger.prove_valid("Fhs.MirBounds", "index_fold_address",
                               z3.And(allowed == z3.ULT(i, count),
                                      distance == z3.If(s < 0, -i, i)*8),
                               detail="Actual helper guard and byte displacement for each folded list.")
            baseline, original = current, helpers
            continue
        require(helpers == original, "changed element addressing")
        for label, a, b in zip(("slice", "matrix", "fold"), baseline, current, strict=True):
            ledger.prove_valid("Fhs.MirBounds", f"TV_bounds_{label}_{mode}", z3.And(a, b),
                               kind="translation_validation", logic="QF_FPBV" if label == "matrix" else "QF_BV",
                               detail=f"Checked and {mode} LLVM {label} paths agree on the contract, "
                                      "including helper arguments or one full loop step and exit.")
