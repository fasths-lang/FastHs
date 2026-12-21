"""LLVM translation checks for the checked sum, adjacent slices and dense product."""
import re

import z3

from compiler_bridge import ROOT, compile_ir
from ir_safety import parse_module, verify_ir_safety
from proof import require
from symexec import SymbolicExecutor
from verify_indexed_views import loop_step


def matrix(ir, fast, expected_mode=0):
    """Observe the complete runtime call and result, including failure without a call."""
    m, k, n, a, b, size = z3.BitVecs("mk_m mk_k mk_n mk_a mk_b mk_size", 64)
    ptr, left, right, result = [("ptr", -i, ()) for i in range(1, 5)]
    events = []

    def multiply(args, mem, path):
        dst, *inputs = args
        events.append((path, inputs))
        require(dst[0] == "ptr" and dst[2] == (), "invalid matrix output slot")
        mem[dst[1]] = (result, size)
        return z3.BoolVal(True), None, mem

    ex = SymbolicExecutor(parse_module(ir), external_models={"fast_rt_matmul_f64": multiply})
    name = ex.find_function("Data_Matrix_Sized_tryMul" + ("", "Native", "Fast")[expected_mode])
    zero = z3.BitVecVal(0, 64)
    body = re.search(rf"^define .*?@{name}\([^\n]*\n(.*?)^}}", ir, re.S | re.M)[1]
    layout = re.search(r"getelementptr inbounds (%\w+), ptr %out,", body)[1]
    tag_ty = ex.types[layout][0]
    require(tag_ty in ("i8", "i64"), "unexpected Maybe tag")
    tag0 = z3.BitVecVal(0, int(tag_ty[1:]))
    initial = (tag0, (zero, zero, (left, zero)))
    args = [ptr, (m, k, (left, a)), (k, n, (right, b))]
    ok, _, cut, mem = ex.call(name, args, mem={-1: initial})
    raw = ex.find_function("Data_Matrix_multiplyWith")
    require((raw in ex.visited) != fast, "unexpected matrix specialization")
    require(len(events) == 1, "expected one possible matrix product")
    called, (mode, rows, inner, cols, x, lenx, y, leny) = events[0]
    tag, (h, w, (data, length)) = mem[-1]
    fits = z3.And(m >= 0, n >= 0, z3.Or(m == 0, n <= z3.BitVecVal((2**63-1)//8, 64) / m))
    return z3.And(ok, z3.Not(cut), called == fits, tag == z3.If(fits, tag0 + 1, tag0),
                  z3.Implies(fits, z3.And(mode == expected_mode, rows == m, inner == k, cols == n,
                                          ex._ptr_eq(left, x), a == lenx, ex._ptr_eq(right, y), b == leny,
                                          h == m, w == n, ex._ptr_eq(result, data), length == size)))


def reduction(ir, fast, *, chains=False):
    """Use the actual scalar back edge as the induction step for sum."""
    workers = [f for f in re.findall(r"^define internal fastcc .*?^}", ir, re.S | re.M)
               if "loop_head_" in f and "_Data_Sized_finFor(" in f]
    require(len(workers) == 1, "expected exactly one scalar reducer")
    witness = z3.BoolVal(True) if fast else loop_step(ir, workers[0], False, reduction=True)[1]
    symbol = "fast_rt_reduce_int" if fast else re.search(r"@(\w+)\(", workers[0])[1]
    module = parse_module(ir)
    base = ("ptr", -9, ())
    span, k, m = z3.BitVecs("rd_span rd_k rd_m", 64)
    spans = z3.BitVecs("rd_s1 rd_s2 rd_s3", 64)
    values = z3.BitVecs("rd_first rd_second rd_third", 64)
    count = z3.If(span < 0, -(span >> 1), span >> 1)

    def execute(name, original, joined=None, dynamic=False):
        slices, calls = [], []
        # Each leaf has an arbitrary modular sum. The partition and
        # associativity lemmas license their sum only for adjacent leaves.
        merged = fast and joined is not None
        pieces = [joined] if merged else original
        total = sum(values[:max(1, len(original))])
        results = [total] if merged else values

        def view(args, mem, path):
            slices.append((path, args))
            return z3.BoolVal(True), (("ptr", -len(slices), ()), spans[len(slices)-1]), mem

        def fold(args, mem, path):
            calls.append((path, args))
            return z3.BoolVal(True), results[len(calls)-1], mem

        ex = SymbolicExecutor(module, external_models={"fh_list_slice": view, symbol: fold})
        arguments = [k, m] if dynamic else []
        ok, value, cut, _ = ex.call(ex.find_function(name), arguments + [(base, span)])
        checks = [ok, z3.Not(cut), value == total]
        require(len(slices) == len(pieces) and len(calls) == max(1, len(pieces)), "wrong loop count")
        for (path, ((ptr, encoded), i, n, stride)), (off, length) in zip(slices, pieces, strict=True):
            require(stride == ("sizeof", "i64"), "unexpected reduction stride")
            checks += [path, ex._ptr_eq(ptr, base), encoded == span, i == off, n == length]
        for j, (path, args) in enumerate(calls):
            ptr = ("ptr", -j-1, ()) if pieces else base
            encoded = spans[j] if pieces else span
            if fast:
                actual, signed, op = args
                checks += [path, ex._ptr_eq(ptr, actual), signed == encoded >> 1, op == 0]
            else:
                (actual, s), i, acc = args
                checks += [path, ex._ptr_eq(ptr, actual), s == encoded, i == 0, acc == 0]
        domain = count == 259 if pieces else True
        if dynamic:
            domain = z3.And(k >= 0, m >= 0,
                            z3.ULE(z3.ZeroExt(1, k) + z3.ZeroExt(1, m), z3.ZeroExt(1, count)))
        return z3.Implies(domain, z3.And(*checks))

    if chains:
        return [z3.And(witness, execute("Main_left", [(1, 127), (128, 128), (256, 2)], (1, 257)),
                       execute("Main_right", [(0, 128), (128, 128), (256, 3)], (0, 259))),
                z3.And(execute("Main_prefix", [(0, k), (k, m)], (0, k+m), dynamic=True),
                       execute("Main_separate", [(0, k), (m, k)], dynamic=True))]
    return [z3.And(witness, execute("Data_Sized_sumInt", [])),
            z3.And(execute("Main_adjacent", [(1, 128), (129, 129)], (1, 257)),
                   execute("Main_run", [(1, 257), (5, 7)]))]


def extremum(ir, fast, mode):
    """Check the actual scalar step and seed, or the signed packed reduction call."""
    require(mode in range(1, 6), "invalid reduction mode")
    span, result = z3.BitVecs("ext_span ext_result", 64)
    base = ("ptr", -7, ())
    calls = []
    workers = {re.search(r"@(\w+)\(", fn)[1]: fn
               for fn in re.findall(r"^define internal fastcc .*?^}", ir, re.S | re.M)
               if "loop_head_" in fn and "_Data_Sized_finFor(" in fn}
    require(len(workers) == (2 if mode <= 2 else 3), "missing scalar reduction workers")

    def observe(symbol):
        def call(args, mem, path):
            calls.append((symbol, path, args))
            return z3.BoolVal(True), result, mem
        return call

    ex = SymbolicExecutor(parse_module(ir), external_models={
        sym: observe(sym) for sym in (["fast_rt_reduce_int"] if fast else workers)})
    suffix = ("minimumInt", "maximumInt", "xorInt", "orInt", "andInt")[mode-1]
    name = ex.find_function("Data_Sized_" + suffix)
    ok, value, cut, _ = ex.call(name, [(base, span)])
    require(len(calls) == 1, "extremum should perform one reduction")
    symbol, path, args = calls[0]
    checks = [ok, z3.Not(cut), path, value == result]
    if fast:
        ptr, n, op = args
        checks.extend([ex._ptr_eq(base, ptr), n == span >> 1, op == mode])
    else:
        (ptr, encoded), start, seed = args
        checks.extend([ex._ptr_eq(base, ptr), encoded == span, start == 0,
                       seed == (2**63-1, -(2**63), 0, 0, -1)[mode-1],
                       loop_step(ir, workers[symbol], False, extremum=mode)[1]])
    return z3.Implies(span >> 1 != 0 if mode <= 2 else True, z3.And(*checks))


def flow(ir, fast, *, bits=False):
    """Follow the actual slice, fold, branch and user arithmetic edges.
    Give each original interval an arbitrary value. Only a complete
    adjacent pair on the same buffer may return a combined value.
    """
    module = parse_module(ir)
    ptrs = [("ptr", -101-i, ()) for i in range(2)]
    spans = z3.BitVecs("df_x df_y", 64)
    a, b, c, d = z3.BitVecs("df_a df_b df_c df_d", 64)
    op, size = (3, 259) if bits else (0, 9)
    workers = [re.search(r"@(\w+)\(", f)[1]
               for f in re.findall(r"^define internal fastcc .*?^}", ir, re.S | re.M)
               if "loop_head_" in f and "_Data_Sized_finFor(" in f and (not bits or "xor i64" in f)]
    require(len(workers) == 1, "expected scalar reduction worker")
    symbol = "fast_rt_reduce_int" if fast else workers[0]

    def execute(name, original, joined, expected, flag=None):
        plan = joined if fast and joined else original
        slices, calls = [], []
        def view(args, mem, path):
            slices.append((path, args))
            idx = len(slices)-1
            require(idx < len(plan), "unexpected slice")
            buf, _, length, _ = plan[idx]
            # A view may have either direction. Retain its signed length.
            enc = z3.If(spans[buf] < 0, z3.BitVecVal(-length*2, 64), z3.BitVecVal(length*2, 64))
            return z3.BoolVal(True), (("ptr", -1-idx, ()), enc), mem

        def fold(args, mem, path):
            calls.append((path, args))
            require(len(calls) <= len(plan), "extra reduction")
            return z3.BoolVal(True), plan[len(calls)-1][3], mem

        ex = SymbolicExecutor(module, external_models={"fh_list_slice": view, symbol: fold})
        nargs = max(buf for buf, *_ in original)+1
        args = [] if flag is None else [z3.BoolVal(flag)]
        ok, ret, cut, _ = ex.call(ex.find_function("Main_"+name), args + list(zip(ptrs, spans))[:nargs])
        require(len(plan) == len(slices) == len(calls), "incomplete reduction trace")
        checks = [ok, z3.Not(cut), ret == expected]
        for idx, ((buf, off, length, _), (path, data), (run, args)) in enumerate(
                zip(plan, slices, calls, strict=True)):
            (base, enc), i, n, stride = data
            require(stride == ("sizeof", "i64"), "invalid slice stride")
            checks.extend([path, run, ex._ptr_eq(base, ptrs[buf]), enc == spans[buf], i == off, n == length])
            count = z3.If(spans[buf] < 0, z3.BitVecVal(-length, 64), z3.BitVecVal(length, 64))
            if fast:
                ptr, signed, actual = args
                checks.extend([signed == count, actual == op])
            else:
                (ptr, span), start, seed = args
                checks.extend([span == count*2, start == 0, seed == 0])
            checks.append(ex._ptr_eq(ptr, ("ptr", -1-idx, ())))
        domain = z3.And(*[z3.Or(s >> 1 == size, s >> 1 == -size) for s in spans[:nargs]])
        return z3.Implies(domain, z3.And(*checks))

    if bits:
        leaves = [(0, 0, 127, a), (0, 127, 132, b)]
        return [z3.And(execute("segments", leaves, [(0, 0, 259, a ^ b)], a ^ b),
                       execute("mixed", leaves, None, a | b))]
    full = [(0, 0, 3, a), (0, 3, 6, b)]
    return [execute("mix", [(0, 3, 4, a), (1, 2, 5, b), (0, 0, 3, c), (1, 7, 2, d)],
                    [(1, 2, 7, b+d), (0, 0, 7, c+a)], (b+d)*2+(a+c)),
            z3.And(execute("shared", full, None, (a+b)*a),
                   execute("different", [(0, 0, 3, a), (1, 3, 6, b)], None, a+b)),
            z3.And(execute("choose", full, [(0, 0, 9, a+b)], a+b, True),
                   execute("choose", [(0, 3, 4, a), (0, 1, 2, b)], [(0, 1, 6, b+a)], a+b, False))]


def joined(ir, fast):
    """Check both the successful byte and exactly which inputs trap."""
    ex = SymbolicExecutor(parse_module(ir), max_loop_iters=6)
    def bv(n):
        return z3.BitVecVal(n, 64)
    x, y = z3.BitVecs("join_x join_y", 64)
    flag = z3.Bool("join_flag")
    literal = next(k for k, data in ex.mod.byte_strings.items() if data.rstrip(b"\0") == b"abc")
    view = (("ptr", literal, ()), z3.BitVecVal(3, 64))
    index = z3.If(y < 0, x & 3, 4 + (x & 3))
    switch = z3.If(y == 0, x & 1, z3.If(y == 1, 2+(x & 1), z3.If(x < 0, bv(4), bv(5))))
    valid = z3.ULT(x, 3)
    byte = x + ord("a")
    def check(name, params, guards, domain, expected):
        target = ex.find_function("Main_"+name)
        head = ex.functions[target].header
        start = ir.index(head)
        body = ir[start:ir.index("\n}", start)]
        require(body.count("call void @fast_rt_panic(") == guards, "wrong check count at join "+name)
        if name == "switched":
            require("switch i64 " in body, "expected a real tag switch before the joined access")
        ok, result, cut, _ = ex.call(target, params)
        return z3.And(ok == domain, z3.Not(cut), z3.Implies(ok, result == expected))
    return [check("joined", [x,y], int(not fast), True, ord("a")+index),
            check("switched", [x,y], int(not fast), True, ord("a")+switch),
            check("checked", [view,x,flag], 2 if fast else 3, valid, byte*2+z3.If(flag,bv(3),bv(-4))),
            check("partial", [view,x,flag], 2, valid, z3.If(flag,byte,bv(3))+byte)]


def memory_laws(ledger):
    valid = ledger.prove_valid
    x,y,i,j,m,n,p,q,b,w = z3.Ints("ml_x ml_y ml_i ml_j ml_m ml_n ml_p ml_q ml_b ml_w")
    valid("Fhs.MirAlgebra", "memory_radix",
          z3.Implies(z3.And(m > 0, 0 <= x, x < m, 0 <= y, y < m, 0 <= i, i < n),
                     z3.And(0 <= m*i+x, m*i+x < m*n, (m*i+x == m*j+y) == z3.And(x == y,i == j))),
          kind="inductive", logic="QF_NIA",
          detail="An in-range digit and a unique prefix give a unique cell below the enlarged product.")
    valid("Fhs.MirAlgebra", "memory_carry",
          z3.Implies(z3.And(0 <= x, x < m, 0 <= i, i < n),
                     z3.And(z3.If(x+1 == m, (i+1)*m, i*m+x+1) == i*m+x+1,
                            (i*m+x+1 == n*m) == z3.And(x+1 == m, i+1 == n))),
          kind="inductive", logic="QF_NIA",
          detail="Incrementing the low digit or resetting it and carrying advances the linear rank exactly once.")
    for depth,bits in ((2,29),(3,19),(4,14)):
        cap = 1 << bits
        valid("Fhs.MirAlgebra", f"memory_extent_{depth}",
              z3.Implies(z3.And(1 <= p, p <= cap**(depth-1), 1 <= n, n <= cap),
                         z3.And(1 <= p*n, p*n <= cap**depth, 16*p*n < 2**63, n+32 < 2**63)),
              kind="inductive", logic="QF_NIA",
              detail="Guarded dimensions fit both packed planes, byte strides and the last unclipped strip endpoint.")
    valid("Fhs.MirAlgebra", "memory_planes",
          z3.Implies(z3.And(0 <= x, x < p, 0 <= y, y < p, 2*p <= n),
                     z3.And(x < p+y, p+y < n, p+x < n)),
          logic="QF_LIA", detail="The transpose stores cannot alias any source and fit the checked forward span.")
    # Two arbitrary iterations with these read/write sets commute even
    # for unrelated update functions of coordinates and the value read.
    store, read = z3.Store, z3.Select
    heap = z3.Array("ml_cells", z3.IntSort(), z3.IntSort())
    f = z3.Function("ml_f", z3.IntSort(), z3.IntSort())
    g = z3.Function("ml_g", z3.IntSort(), z3.IntSort())
    def first(a):
        return store(a,x,f(read(a,i)))
    def second(a):
        return store(a,y,g(read(a,j)))
    valid("Fhs.MirAlgebra", "memory_commute",
          z3.Implies(z3.And(x != y, x != j, y != i), first(second(heap)) == second(first(heap))),
          kind="inductive", logic="QF_AUFLIA",
          detail="Adjacent independent cell updates commute. A read may alias its own write.")
    ledger.prove_sat("Fhs.MirAlgebra", "memory_carried",
                     z3.And(x != y, x == j, first(second(heap)) != second(first(heap))),
                     logic="QF_AUFLIA", detail="Removing the read-after-write test permits observable reordering.")
    end = z3.If(b+w < m, b+w, m)
    width = end-b
    rank = b*n+j*width+i-b
    following = z3.If(i+1 < end, b*n+j*width+(i+1)-b,
                      z3.If(j+1 < n, b*n+(j+1)*width, end*n))
    valid("Fhs.MirAlgebra", "memory_strip",
          z3.Implies(z3.And(0 <= b, b < m, w > 0, b <= i, i < end, 0 <= j, j < n),
                     z3.And(b < end, end <= m, b*n <= rank, rank < end*n, following == rank+1,
                            (following == m*n) == z3.And(i+1 == end,j+1 == n,end == m))),
          kind="inductive", logic="QF_NIA", som=True,
          detail="Clipping partitions all rows. Both carries and a strip transition advance the rank by one.")
    height, stride = z3.BitVecs("ml_height ml_stride", 64)
    eligible = z3.Bool("ml_eligible")
    ok = z3.If(eligible, z3.BitVecVal(1,64), z3.BitVecVal(0,64))
    prefer = z3.If(height & 63 == 0, ok, 0)
    prefer = z3.If(stride > 512, ok, prefer)
    dispatch = z3.If(height <= 32, ok, prefer)
    valid("Fhs.MirAlgebra", "memory_dispatch",
          (dispatch == 1) == z3.And(eligible,z3.Or(height <= 32, stride > 512, height & 63 == 0)),
          detail="The cache heuristic can retain the original loop but can never override a failed bounds check.")
    hint = z3.BitVec("ml_hint", 64)
    lower = z3.If(hint < 1, z3.BitVecVal(1,64), hint)
    choice = z3.If(lower > 32, z3.BitVecVal(32,64), lower)
    valid("Fhs.MirAlgebra", "memory_cache",
          z3.And(choice >= 1, choice <= 32, z3.Implies(z3.And(hint >= 1, hint <= 32), choice == hint),
                 z3.Implies(z3.And(height > 0, height <= 2**29), height+choice > height)),
          detail="Even a hostile cache hint yields a progressing strip, with no signed overflow.")


def memory_kernel(ir, fast):
    """Run the actual checked and transformed workers over aliased, symbolic i64 cells."""
    module = parse_module(ir)
    def bv(n):
        return z3.BitVecVal(n, 64)

    def run(name, dims, count, reverse=False, trap=False, hint=32):
        ptr = ("ptr", -1, ())
        span = bv(1+(-2 if reverse else 2)*count)
        cells = tuple(z3.BitVec(f"mem_{name}_{i}", 64) for i in range(count))
        events, checks = [], []

        def access(known):
            def model(args, mem, path):
                (head, size), index, stride = args
                require(head == ptr and stride == ("sizeof", "i64"), "different backing store or cell type")
                pos = z3.simplify(index).as_signed_long()
                good = 0 <= pos < count
                active = z3.simplify(path)
                require(z3.is_true(active) or z3.is_false(active), "expected a concrete iteration schedule")
                if z3.is_true(active):
                    events.append((known, pos))
                    checks.extend([size == span, z3.BoolVal(not known or good)])
                physical = count-1-pos if reverse else pos
                return z3.BoolVal(good), ("ptr", -1, (physical if good else 0,)), mem
            return model

        hints = []
        def strip(args, mem, path):
            if z3.is_true(z3.simplify(path)):
                hints.append(args[0] == bv(dims[1]))
            return z3.BoolVal(True), bv(hint), mem

        # When a complete transpose cannot be scheduled, its original
        # row worker can still take the independent affine copy path.
        rows = []
        def affine_copy(args, mem, path):
            if z3.is_false(z3.simplify(path)):
                return z3.BoolVal(True), bv(0), mem
            require(z3.is_true(z3.simplify(path)) and name == "transposeCopy",
                    "unexpected affine transfer or symbolic schedule")
            m,n = dims
            row = len(rows)
            src,dst = row*n,m*n+row
            a,an,b,bn,c,cn,*tail = args
            require(a==b==c==ptr, "transpose changed the backing storage")
            checks.extend([an==bv(count),bn==bv(count),cn==bv(count)])
            checks.extend(v==bv(w) for v,w in zip(tail,(0,n,1,src,1,src,m,dst,0),strict=True))
            # Disjoint planes. The last row of a truncated destination
            # must retry the checked scalar loop before its first store.
            valid = not reverse and 0 < n and src+n<=m*n<=dst and dst+(n-1)*m<count
            rows.append(valid)
            if valid:
                updated = list(mem[-1])
                for j in range(n):
                    events.extend([(False,src+j),(False,dst+j*m)])
                    updated[dst+j*m] = mem[-1][src+j]
                mem = {**mem,-1:tuple(updated)}
            return z3.BoolVal(True),bv(int(valid)),mem

        ex = SymbolicExecutor(module, max_loop_iters=40,
                              external_models={"fh_packed_at": access(False), "fh_packed_known": access(True),
                                               "fast_rt_try_affine_int": affine_copy, "fast_rt_block_rows": strip})
        ok, result, cut, mem = ex.call(ex.find_function("Main_"+name), [*map(bv, dims), (ptr,span)],
                                       mem={-1:cells})
        checks.extend([z3.Not(cut), z3.Not(ok) if trap else ok])
        if fast and name == "transposeCopy" and trap:
            checks.append(z3.BoolVal(rows == [True,False]))
        if trap:
            checks.append(z3.BoolVal(bool(events) and not any(k for k,_ in events) and events[-1][1] >= count))
            return z3.And(*checks)
        expected = list(reversed(cells)) if reverse else list(cells)
        m,n = dims[:2]
        height = dims[2] if len(dims) >= 3 else 1
        bands = dims[3] if len(dims) == 4 else 1
        for i in range(m):
            for j in range(n):
                for k in range(height):
                    p = (k*n+j)*m+i
                    if name == "tensor":
                        for l in range(bands):
                            offset = ((j*height+k)*m+i)*bands+l
                            expected[offset] += i-j+k-l
                    elif name == "transposeCopy":
                        expected[m*n+p] = expected[i*n+j]
                    elif name == "overlap":
                        expected[p] = expected[i*n+j]+1
                    elif name == "neighbor":
                        expected[p] = expected[p+1]+1
                    else:
                        expected[p] += i-j+3*k
        if reverse:
            expected.reverse()
        changed = fast and not reverse and name not in ("overlap","neighbor")
        if name == "transposeCopy" and m > 32 and n <= 512 and m % 64:
            changed = False
            checks.append(z3.BoolVal(rows == [True]*m if fast else not rows))
        checks.extend(hints)
        checks.append(z3.BoolVal(len(hints) == int(changed and name == "transposeCopy")))
        stores = [p for _,p in events[1::2]]
        visits = max(m,0)*max(n,0)*height*bands
        base = m*n if name == "transposeCopy" else 0
        schedule = list(range(base,base+visits))
        if name == "transposeCopy":
            width = min(32,max(1,hint))
            schedule = [base+j*m+i for start in range(0,m,width) for j in range(n)
                        for i in range(start,min(start+width,m))]
        checks.extend([ex._ptr_eq(result[0],ptr), result[1] == span,
                       z3.BoolVal(len(events) == 2*visits),
                       z3.BoolVal([k for k,_ in events] == [changed,False]*visits),
                       z3.BoolVal(not changed or stores == schedule)])
        checks.extend(v == w for v,w in zip(mem[-1],expected))
        return z3.And(*checks)

    return {
        "sweep": z3.And(run("sweep",(2,3),7),run("sweep",(1,1),1),run("sweep",(0,2),1),
                        run("sweep",(2,3),6,reverse=True),run("sweep",(2,3),5,trap=True)),
        "cube": run("cube",(2,3,2),13),
        "tensor": run("tensor",(2,2,2,2),17),
        "transposeCopy": z3.And(run("transposeCopy",(3,2),13,hint=2), run("transposeCopy",(33,2),132),
                                run("transposeCopy",(2,3),12,hint=-1), run("transposeCopy",(2,3),12,hint=92),
                                run("transposeCopy",(2,3),11,trap=True)),
        "overlap": run("overlap",(2,3),6),
        "neighbor": run("neighbor",(2,3),7),
    }


def memory_translations(ledger, auditor):
    memory_laws(ledger)
    text = (ROOT / "tests/ok/dependent_memory.hs").read_text()
    for mode in ("none", "affine", "all", "default"):
        flags = ("-O2",) if mode == "default" else ("-O0", "--mir-passes="+mode)
        ir, _ = compile_ir(text, name="Main", flags=flags)
        auditor.record_ir("MemoryTV_"+mode, ir, verify_ir_safety(ir, require_main=True))
        claims = memory_kernel(ir, mode != "none")
        if mode == "none":
            baseline = claims
            continue
        for name, claim in claims.items():
            ledger.prove_valid("Fhs.MirAlgebra", f"TV_memory_{name}_{mode}", z3.And(baseline[name],claim),
                               kind="translation_validation",
                               detail="Actual LLVM agrees with ordered execution on all symbolic cells, view and traps. "
                                      "Fixed extents, shared packed slot model, dispatch and write order checked.")


def rectangle_laws(ledger):
    valid = ledger.prove_valid
    i, end, seed, a, b, c = z3.BitVecs("rect_i rect_end rect_seed rect_a rect_b rect_c", 64)
    span = z3.SignExt(1, end) - z3.SignExt(1, i)
    valid("Fhs.MirAlgebra", "tile_span",
          z3.And((i >= end) == (span <= 0),
                 z3.Implies(i < end, (((end-i) & -8) == 0) == (span < 8))),
          detail="After excluding empty intervals the unsigned distance fits 64 bits in either direction.")
    identity = z3.Function("rect_row", z3.BitVecSort(64), z3.BitVecSort(64))
    valid("Fhs.MirAlgebra", "tile_empty",
          z3.Implies(z3.And(i >= end, identity(seed) == seed, a == seed), identity(a) == seed),
          kind="inductive", logic="QF_UFBV",
          detail="The empty column loop returns its input on entry. Each additional row thus retains the seed.")
    for width in (2, 4):
        for direction, delta in (("up", width), ("down", -width)):
            after = i+delta
            fits = after <= end if delta > 0 else after >= end
            extent = z3.If(fits, after, i)
            guard = extent > i if delta > 0 else extent < i
            wide_i, wide_end = z3.SignExt(1, i), z3.SignExt(1, end)
            distance = wide_end-wide_i if delta > 0 else wide_i-wide_end
            valid("Fhs.MirAlgebra", f"tile_guard_{direction}_{width}",
                  z3.And(guard == (distance >= width),
                         z3.Implies(guard, z3.SignExt(1, after) == wide_i+delta),
                         z3.Implies(z3.And(distance > 0, z3.Not(guard)), distance < width)),
                  detail="Signed wrap rejects the full tile. The scalar tail has fewer than width rows.")
        length, row, tile, lane = z3.Ints("rect_length rect_row rect_tile rect_lane")
        valid("Fhs.MirAlgebra", f"tile_partition_{width}",
              z3.Implies(z3.And(row >= 0, row < length), z3.And(
                  z3.Xor(row/width < length/width, row >= (length/width)*width),
                  z3.Implies(z3.And(row == width*tile+lane, 0 <= lane, lane < width),
                             z3.And(tile == row/width, lane == row%width)))),
              logic="QF_LIA", detail="Each row belongs to one complete tile and lane, or to the disjoint scalar tail.")
    for label, op, unit in (("sum", lambda x,y: x+y, 0), ("product", lambda x,y: x*y, 1),
                            ("xor", lambda x,y: x^y, 0), ("or", lambda x,y: x|y, 0), ("and", lambda x,y: x&y, -1)):
        valid("Fhs.MirAlgebra", "tile_fold_"+label,
              z3.And(op(a,unit) == a, op(a,b) == op(b,a), op(op(a,b),c) == op(a,op(b,c)),
                     op(op(seed,a),op(b,c)) == op(op(seed,b),op(a,c))),
              kind="inductive", som=True,
              detail="A lane begins at the identity. Interchanging adjacent independent cells preserves the modular fold.")
    ledger.prove_sat("Fhs.MirAlgebra", "tile_repeated_seed",
                     z3.And(seed != 0, seed+a+b != (seed+a)+(seed+b)),
                     detail="Copying the initial sum into every lane is observable.")


def rectangle(ir, fast):
    """Execute actual loop calls with concrete rectangles and symbolic i64 seed and salt."""
    ex = SymbolicExecutor(parse_module(ir), max_loop_iters=12)
    salt, seed = z3.BitVecs("rect_salt rect_seed", 64)
    def bv(n):
        return z3.BitVecVal(n, 64)
    reached = set()
    def run(name, dims, args, expected):
        ex.visited.clear()
        ok, result, cut, _ = ex.call(ex.find_function("Main_"+name), list(map(bv, dims))+args)
        reached.update(ex.visited)
        if name in ("grid", "backwards"):
            start, end, lo, hi = dims
            w, minimum = (4, 1) if name == "grid" else (2, 8)
            tiled = any(f.endswith("_tile"+str(w)) for f in ex.visited)
            require(tiled == (fast and end-start >= w and hi-lo >= minimum),
                    f"wrong dispatch for {name} at {dims}")
        # Normalize the order of associative BV operators before bit-blasting.
        def normal(v):
            return z3.simplify(v, som=True, sort_sums=True, bv_sort_ac=True)
        return z3.And(ok, z3.Not(cut), normal(result) == normal(expected))
    checks = {"grid": [], "backwards": [], "carried": [], "ragged": []}
    low, high = -(1<<63), (1<<63)-1
    for start, end, lo, hi in ((0,0,0,2), (-2,3,3,3), (0,8,0,2), (-2,3,-1,2),
                               (high-5,high,0,1), (low,low+3,0,8), (0,4,-3,4), (0,4,-3,6)):
        total = seed
        for i in range(start, end):
            for j in range(lo, hi):
                total += (bv(i)*salt) ^ bv(j+7)
        dims = (start, end, lo, hi)
        checks["grid"].append(run("grid", dims, [salt, seed], total))
        total = seed
        for i in range(end, start, -1):
            for j in range(hi, lo, -1):
                total ^= ((bv(i*j)+salt) | bv(i+j*3))+bv(j)
        checks["backwards"].append(run("backwards", dims, [salt, seed], total))
    total = seed
    for i in range(5):
        for j in range(3):
            total = total*3+(i+j)
    checks["carried"].append(run("carried", (5,3), [seed], total))
    checks["ragged"].append(run("ragged", (6,), [seed], seed+sum(i*j for i in range(6) for j in range(i))))
    workers = [f for f in ex.functions if re.search(r"_tile[24]$", f)]
    require(sorted(f[-1] for f in workers) == (["2", "4"] if fast else []) and
            all(f in reached for f in workers), "expected exactly the two independent tiled loops")
    return {name: z3.And(*claims) for name,claims in checks.items()}


def rectangle_translations(ledger, auditor):
    rectangle_laws(ledger)
    text = (ROOT / "tests/ok/dependent_tiles.hs").read_text()
    for mode in ("none", "affine", "all", "default"):
        flags = ("-O2",) if mode == "default" else ("-O0", "--mir-passes="+mode)
        ir, _ = compile_ir(text, name="Main", flags=flags)
        auditor.record_ir("RectangleTV_"+mode, ir, verify_ir_safety(ir, require_main=True))
        claims = rectangle(ir, mode != "none")
        if mode == "none":
            baseline = claims
            continue
        for name, claim in claims.items():
            ledger.prove_valid("Fhs.MirAlgebra", f"TV_rectangle_{name}_{mode}", z3.And(baseline[name], claim),
                               kind="translation_validation",
                               detail="Actual baseline and transformed LLVM agree with the ordered fold on the same inputs. "
                                      "Symbolic seed and salt, fixed extents, no truncated paths.")


def laws(ledger):
    valid = ledger.prove_valid
    i, j, n, m, k, off, total = z3.Ints("kr_i kr_j kr_n kr_m kr_k kr_off kr_len")
    side, left, right, reaches_l, reaches_r = z3.Bools("join_side join_left join_right join_l_live join_r_live")
    valid("Fhs.MirBounds", "join_hull",
          z3.Implies(z3.If(side, z3.And(i <= k, k <= j), z3.And(n <= k, k <= m)),
                     z3.And(z3.If(i < n, i, n) <= k, k <= z3.If(j > m, j, m))),
          logic="QF_LIA", detail="Joining signed intervals admits the value on either incoming path.")
    valid("Fhs.MirBounds", "join_intersection",
          z3.Implies(z3.And(z3.Implies(reaches_l, left), z3.Implies(reaches_r, right),
                            z3.If(side, reaches_l, reaches_r)), z3.If(side, left, right)),
          detail="Only returning edges can reach a join. Every live predecessor must establish the fact.")
    valid("Fhs.MirBounds", "join_loop_stability",
          z3.Implies(z3.And(i >= 0, i < n, j == i, m == n), z3.And(j >= 0, j < m)),
          kind="inductive", logic="QF_LIA", detail="Unwritten index and span survive every continue edge.")
    valid("Fhs.MirBounds", "checked_adjacent_partition",
          z3.Implies(z3.And(off >= 0, n >= 0, m >= 0, off+n+m <= total, total < 2**63),
                     z3.And(n+m < 2**63, off+n < 2**63,
                            z3.And(i >= off, i < off+n+m) ==
                            z3.Xor(z3.And(i >= off, i < off+n), z3.And(i >= off+n, i < off+n+m)))),
          logic="QF_LIA", detail="Every element occurs exactly once, including empty prefixes and suffixes.")
    valid("Fhs.MirBounds", "checked_reverse_span",
          z3.Implies(z3.And(n >= 1, n <= 2**62, i >= 0, i < n),
                     z3.And(i+1 <= n, i+1 < 2**63, n-1-i >= 0, n-1-i < n,
                            -n+1+i == -(n-1-i), n-1-(n-1-i) == i)),
          logic="QF_LIA", kind="inductive",
          detail="Rebasing a negative span visits exactly the reversed positions. The final increment fits.")
    a, b, x, y, z, w = z3.BitVecs("rd_a rd_b rd_x rd_y rd_z rd_w", 64)
    valid("Fhs.MirBounds", "checked_sum_lanes",
          z3.And(a + 0 == a, a+b+x+y+z+w == (a+x+z)+(b+y+w), a+b+x == a+(b+x), x+y == y+x),
          kind="inductive", detail="Modulo 2^64, a lane step, reversal and concatenation preserve the total.")
    valid("Fhs.MirBounds", "checked_matrix_contract",
          z3.Implies(z3.And(k == i, m >= 0, n >= 0, m*n*8 < 2**63, off >= 0, off < m, total >= 0, total < n),
                     z3.And(z3.Not(k != i), (off*n+total+1)*8 <= m*n*8, (off*n+total+1)*8 < 2**63)),
          logic="QF_NIA", detail="The inner check succeeds. Each output element fits only under the separate byte guard.")
    valid("Fhs.MirBounds", "chain_composition",
          z3.Implies(z3.And(0 <= off, off <= i, i <= j, j <= k, k < 2**63),
                     z3.And((i-off)+(j-i)+(k-j) == k-off, k-off < 2**63,
                            (i-off)+((j-i)+(k-j)) == k-off)),
          logic="QF_LIA", kind="inductive", detail="Ordered consecutive intervals compose under either association.")
    valid("Fhs.MirBounds", "dynamic_endpoint",
          z3.Implies(z3.And(a >= 0, b >= 0, x >= 0, z3.ULE(z3.ZeroExt(1, a) + z3.ZeroExt(1, b),
                                                         z3.ZeroExt(1, x))),
                     z3.And(a+b >= a, a+b <= x, (a+b)-a == b)),
          detail="The certified second slice proves that adding dynamic lengths cannot wrap.")
    for op in (1, 2):
        def best(u, v):
            return z3.If(u < v if op == 1 else u > v, u, v)
        seed = z3.BitVecVal(2**63-1 if op == 1 else -(2**63), 64)
        valid("Fhs.MirBounds", f"signed_extremum_{op}",
              z3.And(best(x, seed) == x, best(x, x) == x, best(x, y) == best(y, x),
                     best(best(x, y), z) == best(x, best(y, z))),
              kind="inductive", detail="Signed extrema preserve the nonempty fold under reversal and SIMD regrouping.")
    word = z3.BitVecSort(64)
    k1, k2 = z3.BitVecs("mk_view1 mk_view2", 64)
    product = z3.Function("matrix_bytes", word, word, word, word, word, word, word)
    valid("Fhs.MirBounds", "matrix_mode_transport",
          z3.Implies(z3.And(a == b, x == y, z3.Or(a == 0, a == 1, a == 2)),
                     z3.And(z3.Not(x != y), product(a, z, x, w, k1, k2) == product(b, z, y, w, k1, k2))),
          logic="QF_UFBV", detail="The opaque matrix kernel receives the same rounding mode, dimensions and views.")
    x, y, z = z3.BitVecs("df_x0 df_y0 df_z0", 64)
    for label, combine, seed in (("xor", lambda a, b: a ^ b, 0), ("or", lambda a, b: a | b, 0),
                                 ("and", lambda a, b: a & b, -1)):
        valid("Fhs.MirBounds", "bits_"+label,
              z3.And(combine(seed, x) == x, combine(x, y) == combine(y, x),
                     combine(x, combine(y, z)) == combine(combine(x, y), z)),
              kind="inductive", detail="Identity, reversal and regrouping of whole signed 64-bit lanes.")
    valid("Fhs.MirBounds", "flow_partition",
          z3.Implies(z3.And(i >= 0, n >= 0, m >= 0, i+n+m <= total),
                     z3.And(z3.And(i <= j, j < i+n+m) ==
                            z3.Xor(z3.And(i <= j, j < i+n), z3.And(i+n <= j, j < i+n+m)),
                            z3.Or(j < i, j >= i+n+m) ==
                            z3.Not(z3.Or(z3.And(i <= j, j < i+n), z3.And(i+n <= j, j < i+n+m))))),
          logic="QF_LIA", detail="Adjacent intervals cover each element once, in either order.")
    ledger.prove_sat("Fhs.MirBounds", "flow_shared_mutant",
                     (x+y)*x != (x+y)*(x+y), detail="Replacing another user of a leaf changes the enclosing result.")
    ledger.prove_sat("Fhs.MirBounds", "checked_gap_mutant",
                     z3.And(n > 0, m > 0, i == n, i < n+m, i < n+1),
                     logic="QF_LIA", detail="Joining across a one-element gap would read the wrong element.")


def translations(ledger, auditor):
    laws(ledger)
    rectangle_translations(ledger, auditor)
    memory_translations(ledger, auditor)
    for mode in ("none", "bounds", "all", "default"):
        flags = ("-O2",) if mode == "default" else ("-O0", "--mir-passes=" + mode)
        claims = []
        for name in ("reductions", "matmul", "extrema", "chains", "modes", "flow", "bits", "join"):
            text = (ROOT / f"tests/ok/dependent_{name}.hs").read_text()
            ir, _ = compile_ir(text, name="Main", flags=flags)
            auditor.record_ir(f"KernelTV_{name}_{mode}", ir, verify_ir_safety(ir, require_main=True))
            if name == "join":
                claims.extend(joined(ir, mode != "none"))
            elif name == "reductions":
                claims.extend(reduction(ir, mode != "none"))
            elif name == "extrema":
                claims.extend(extremum(ir, mode != "none", op) for op in (1, 2))
            elif name == "chains":
                claims.extend(reduction(ir, mode != "none", chains=True))
            elif name == "flow":
                claims.extend(flow(ir, mode != "none"))
            elif name == "bits":
                claims.extend(extremum(ir, mode != "none", op) for op in (3, 4, 5))
                claims.extend(flow(ir, mode != "none", bits=True))
            elif name == "modes":
                claims.extend(matrix(ir, mode != "none", op) for op in (1, 2))
            else:
                claims.append(matrix(ir, mode != "none"))
        if mode == "none":
            baseline = claims
            continue
        labels = ("sum", "adjacent", "matmul", "minimum", "maximum", "chain", "prefix", "native", "fast",
                  "interleaved", "shared", "branch", "xor", "or", "and", "bit_segments",
                  "join_hull", "join_switch", "join_checked", "join_partial")
        for label, a, b in zip(labels, baseline, claims, strict=True):
            ledger.prove_valid("Fhs.MirBounds", f"TV_bounds_{label}_{mode}", z3.And(a, b),
                               kind="translation_validation",
                               detail=f"Actual checked and {mode} LLVM {label} agree under the same contract. "
                                      "Runtime kernels and slices are modeled by their call tuples and result.")
