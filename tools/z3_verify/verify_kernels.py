"""Actual primitive ABI translation validation and local scalar/SIMD lemmas.

The ABI check treats native return buffers symbolically. Intrinsics, CPU
feature detection, the C compiler and floating environment are trusted.
"""
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile

import z3

from compiler_bridge import ROOT, FHS
from ir_safety import parse_module, verify_ir_safety
from proof import require
from symexec import SymbolicExecutor


# Each call has leading Int arguments followed by Str (pointer,length) or list (pointer,encoded span) pairs.
CALLS = (("Base64", "compactBase64", "baseCall", "base64", 1, 1),
         ("Media", "mediaBytes", "mediaCall", "media_kernel", 1, 2),
         ("Media/Buffer", "mediaInto", "intoCall", "media_into", 1, 3),
         ("Matrix", "schurBytes", "schurCall", "schur_f64", 4, 1),
         ("../Numeric/Sparse", "sparseKernel", "sparseCall", "sparse_f64", 4, 4),
         ("Matrix", "jacobiBytes", "jacobiCall", "jacobi_f64", 4, 1),
         ("Matrix", "productBytes", "matrixCall", "matmul_f64", 4, 2),
         ("Aeson", "columnScan", "columnsCall", "json_columns", 0, 3))


def kernel_ir(auditor):
    # Only installed modules may declare these primitives. Copy the actual
    # signatures into a private library with no export list, without changing
    # the compiler's trust policy or making raw builders public.
    with tempfile.TemporaryDirectory(prefix="fhs-kernel-tv-") as temp:
        root = Path(temp)
        lib = root / "lib"
        lib.mkdir()
        shutil.copyfile(ROOT/"lib/FastPrelude.hs", lib/"FastPrelude.hs")
        (root/"rt").mkdir()
        shutil.copyfile(ROOT/"rt/list.ll", root/"rt/list.ll")
        decls = ["module KernelDecls where"]
        for module, name, _, _, _, _ in CALLS:
            source = (ROOT/"lib/Data"/(module+".hs")).read_text()
            lines = re.findall(rf"^{name} (?:::|= _primitive).*", source, re.M)
            require(len(lines) == 2, "missing primitive " + name)
            decls.extend(lines)
        (lib/"KernelDecls.hs").write_text("\n".join(decls)+"\n")
        # Absolute installation paths appear in pattern-failure literals.
        # Compile from the private root with stable names in every run.
        source = Path("KernelTV.hs")
        shutil.copyfile(Path(__file__).with_name(source.name), root/source)
        for mode in ("none", "all"):
            path = root / (mode+".ll")
            subprocess.run([FHS, "-O2", "-S", "--mir-passes="+mode, source, "-o", path],
                           check=True, env=dict(os.environ, FASTHS_DIR="."), cwd=root, timeout=90)
            code = path.read_text()
            require(temp not in code, "temporary directory leaked into kernel LLVM")
            auditor.record_ir("KernelTV-"+mode, code, verify_ir_safety(code, require_main=True))
            yield SymbolicExecutor(parse_module(code))


def prove_abi(ledger, auditor):
    before, after = kernel_ir(auditor)
    for _, name, wrapper, suffix, ni, ns in CALLS:
        args = [z3.BitVec(name+"_arg"+str(i), 64) for i in range(ni)]
        expected = list(args)
        for i in range(ns):
            pair = (("ptr", name+"_src"+str(i), ()), z3.BitVec(name+"_len"+str(i), 64))
            args.append(pair)
            expected.extend(pair)
        result = (("ptr", name+"_result", ()), z3.BitVec(name+"_size", 64))

        stateful = name == "mediaInto"
        if stateful:
            args.append(z3.BitVec(name+"_world", 8))
            result = (z3.BitVec(name+"_status", 64),)

        def observe(ex):
            calls = []
            def model(values, mem, path):
                if stateful:
                    require(len(values) == len(expected), "in-place runtime ABI arity")
                    calls.append((path, values))
                    return z3.BoolVal(True), result[0], mem
                slot, *actual = values
                require(len(actual) == len(expected), "runtime ABI arity")
                calls.append((path, actual))
                ex._mem_write(mem, slot, result)
                return z3.BoolVal(True), None, mem
            ex.external_models = {"fast_rt_"+suffix: model}
            ok, value, cut, _ = ex.call(ex.find_function("KernelTV_"+wrapper), args)
            require(len(calls) == 1, "expected a single native invocation")
            path, actual = calls[0]
            observed = (value,) if stateful else value
            return z3.And(ok, path, z3.Not(cut)), [*actual, *observed]

        def equal(left, right):
            require(len(left) == len(right), "runtime trace arity")
            return z3.And(*[a == b for a, b in zip(left, right)])

        ok, original = observe(before)
        done, optimized = observe(after)
        ledger.prove_valid("Fhs.LLVM", "kernel_abi_"+name,
                           z3.And(ok, equal(original, [*expected, *result])),
                           detail="All scalar inputs, distinct symbolic buffer views, arbitrary native result.")
        ledger.prove_valid("Fhs.LLVM", "kernel_tv_"+name,
                           z3.And(ok, done, equal(original, optimized)),
                           kind="translation_validation",
                           detail="Actual LLVM none vs all, call arguments, view lengths and returned buffer or status.")
        # Reversing one pointer-length argument with a different view's
        # length (or the mode) must be observable on nonconstant inputs.
        mutant = list(optimized)
        mutant[ni+1] = optimized[0 if ni else ni+3]
        ledger.prove_sat("Fhs.LLVM", "kernel_wrong_length_"+name, z3.Not(equal(original, mutant)))


def prove_base64(ledger):
    rt = "rt/simd.inc"
    source = (ROOT/rt).read_text()
    def table(name):
        text = source.split("const __m256i " + name + " =", 1)[1].split(";", 1)[0]
        return list(map(int, re.findall(r"-?\d+", text.split("_mm_setr_epi8(")[1])))
    offsets, bias, deltas = map(table, ("offsets", "bias", "deltas"))
    require(all(len(t) == 16 for t in (offsets, bias, deltas)), "bad Base64 LUT")
    def byte(v):
        return z3.BitVecVal(v, 8)
    def lookup(t, i):
        value = byte(0)
        for j, x in enumerate(t):
            value = z3.If(i == j, byte(x), value)
        return value
    alphabet = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
    c = z3.BitVec("b64_input", 8)
    index = z3.LShR(c, 4) + z3.If(c > 43, byte(1), byte(0))
    valid = (c + lookup(bias, index)) >= 0
    sextet = c + lookup(deltas, index)
    ledger.prove_valid(rt, "avx2_classification_all_octets", z3.And(
        valid == z3.Or(*[c == a for a in alphabet]),
        *[z3.Implies(c == a, sextet == i) for i, a in enumerate(alphabet)]))
    enc = z3.If(z3.UGT(c, 51), c-51, byte(0)) + z3.If(c > 25, byte(1), byte(0))
    ledger.prove_valid(rt, "avx2_encode_alphabet", z3.Implies(z3.ULT(c, 64),
                       c + lookup(offsets, enc) == lookup(alphabet, c)))
    # Check all 8 shuffled triples, including the 128-bit lane boundary.
    order = list(map(int, re.findall(r"\d+", source.split("order = _mm256_setr_epi8(")[1].split(");")[0])))
    require(len(order) == 32 and all(0 <= x < 16 for x in order), "invalid shuffle")
    require("0x0fc0fc00" in source and "0x04000040" in source and
            "0x003f03f0" in source and "factor = 0x01000010" in source, "review sextet multipliers")
    data = [z3.BitVec(f"b64_byte_{i}", 8) for i in range(32)]
    checks = []
    for i in range(8):
        x, y, w, v = [data[16*(i//4)+idx] for idx in order[4*i:4*i+4]]
        lo, hi = z3.Concat(y, x), z3.Concat(v, w)
        def partial(t, mask, mul, mask2, mul2):
            even = z3.Extract(31, 16, z3.ZeroExt(16, t & mask)*mul)
            return even | ((t & mask2)*mul2)
        l = partial(lo, 0xfc00, 0x40, 0x03f0, 16)
        h = partial(hi, 0x0fc0, 0x400, 0x003f, 256)
        s = [z3.Extract(b+7, b, word) for word in (l,h) for b in (0,8)]
        triple = z3.Concat(*data[4+3*i:7+3*i])
        checks += [s[j] == z3.ZeroExt(2, z3.Extract(23-6*j, 18-6*j, triple)) for j in range(4)]
        a,b,c0,d = [z3.ZeroExt(24, x) for x in s]
        # VPMADDUBSW and VPMADDWD do not saturate or wrap on valid lanes.
        u, v = a*64+b, c0*64+d
        checks.append(z3.And(z3.ULE(u,4095), z3.ULE(v,4095), u*4096+v == z3.ZeroExt(8,triple)))
    ledger.prove_valid(rt, "avx2_shuffle_multiply_and_madd_inverse", z3.And(*checks))
    n, i, j = z3.Ints("b64_length b64_source b64_dest")
    size = n/4*3 + z3.If(n%4==0,0,n%4-1)
    ledger.prove_valid(rt, "avx2_exact_buffer_extents", z3.And(
        z3.Implies(z3.And(n>0,n<2**63), ((n-1)/3 < (2**63-1)//4) == (4*((n+2)/3)<2**63)),
        z3.Implies(z3.And(i>=6, i%3==0, n-i>=28), z3.And(i-4>=0, i-4+32<=n, i/3*4+32<=n/3*4)),
        z3.Implies(z3.And(j>=0, j%24==0, n%4!=1, size-j>=32),
                   z3.And(j/3*4+32<=n, j+32<=size, size-(j+24)>=8))), logic=None)


def prove_matrix(ledger):
    src = (ROOT/"rt/simd.inc").read_text()
    mr,nr,kc,mc,nc = [int(re.search(r"MAT_"+name+r"=(\d+)",src)[1]) for name in ("MR","NR","KC","MC","NC")]
    require((mr,nr) == (4,12) and mc%mr == nc%nr == 0 and kc > 0, "review tile layout")
    barrier = src.split("#define MAT_KEEP_SUMS()", 1)[1].split("#else", 1)[0]
    sums = re.findall(r'"\+x"\(c(\d)(\d)\)', barrier)
    require('__asm__ volatile("" :' in barrier and
            sums == [(str(r), str(c)) for r in range(mr) for c in range(nr//4)],
            "Win64 empty asm must tie every accumulator to its own input")
    row, col = z3.Ints("mat_register_row mat_register_col")
    ledger.prove_valid("rt/simd.inc", "win64_register_boundary_covers_matrix_tile",
        z3.Implies(z3.And(0 <= row, row < mr, 0 <= col, col < nr),
                   z3.Sum(*[z3.If(z3.And(row == int(r), col/4 == int(c)), 1, 0)
                            for r, c in sums]) == 1), logic=None)
    m,n,k,i,j,t = z3.Ints("m_rows m_cols m_inner m_i m_j m_t")
    ordered = src.split("/* Specialize the complete loop nest.", 1)[1].split("void fast_rt_matmul_f64(", 1)[0]
    dims = re.search(r"enum \{ MR = (\d+), NR = WIDTH, KC = (\d+) \}", ordered)
    require(dims and '_Pragma("clang fp contract(off)")' in ordered and "MAT_STRICT" in ordered
            and "static __attribute__((aligned(64))) void NAME(" in ordered
            and "for (; j+NR <= n; j += NR)" in ordered
            and "sums[q] += left * mat_read(b, t*n+j+q)" in ordered
            and "mat_write(c, (i+r)*n+j+q, sums[q])" in ordered
            and "for (int64_t q = j; q < n; ++q)" in ordered
            and "sum += mat_read(a, (i+r)*k+t) * mat_read(b, t*n+q)" in ordered
            and "mat_ordered_rows(c, a, b, rows, m, k, n)" in src, "review ordered tile loop")
    h, block = map(int, dims.groups())
    widths = re.findall(r"ORDERED_ROWS\(mat_ordered(\d+), (\d+), MAT_HINT(\d+)\)", ordered)
    require((h, block) == (4, 64) and widths == [(s, s, s) for s in ("4", "8", "16")]
            and "if (n < 16 && n%8 >= 4)" in ordered
            and "else if (n >= 16 && n%16 < 8 && k >= 16)" in ordered
            and re.findall(r"mat_ordered(\d+)\(c, a, b, first, m, k, n\)", ordered) == ["4", "16", "8"],
            "review portable panel selection")
    small = z3.And(n < 16, n%8 >= 4)
    wide = z3.And(n >= 16, n%16 < 8, k >= 16)
    tail = z3.If(small, n%4, z3.If(wide, n%16, n%8))
    ledger.prove_valid("rt/simd.inc", "ordered_width_choice",
                       z3.Implies(z3.And(k >= 4, n >= 4),
                                  z3.And(z3.Not(z3.And(small, wide)), tail <= n%8,
                                         z3.If(small, n >= 4, z3.If(wide, n >= 16, n >= 8)))),
                       logic=None, detail="The chosen kernel has a complete tile and at most the old scalar suffix.")
    for _, number, _ in widths:
        w = int(number)
        suffix = "" if w == 8 else "_"+number
        first = z3.Int("tile_first")
        row, col, depth = i-(i-first)%h, j-j%w, t-t%block
        height = z3.If(m-row < h, m-row, h)
        width = z3.If(n-col < w, n-col, w)
        end_depth = z3.If(k-depth < block, k, depth+block)
        def valid(module, label, *args, **kwargs):
            ledger.prove_valid(module, label + suffix, *args, **kwargs)
        valid("rt/simd.inc", "ordered_tile_coverage",
              z3.Implies(z3.And(first >= 0, first <= i, i < m, j >= 0, j < n, t >= 0, t < k),
                         z3.And(row >= first, (row-first)%h == 0, col%w == 0, depth%block == 0,
                                i-row >= 0, i-row < height, height <= h, j-col >= 0, j-col < width,
                                width <= w, depth <= t, t < end_depth, end_depth <= k,
                                z3.Or(end_depth == k, end_depth == depth+block))),
              logic=None, detail="Nonzero starting row and partial output panels cover the unprocessed rectangle.")
        tiled = n-n%w
        valid("rt/simd.inc", "ordered_tile_fringe",
              z3.Implies(z3.And(n >= 0, j >= 0, j < n),
                         z3.And(tiled >= 0, tiled <= n, tiled%w == 0, n-tiled < w,
                                z3.Xor(col+w <= n, j >= tiled),
                                z3.Implies(j >= tiled, col == tiled),
                                z3.Implies(j < tiled, z3.And(width == w, col+w <= tiled)))),
              logic=None, detail="Full panels and the scalar suffix partition every live row exactly once.")
        r, q, base = z3.Ints("tile_r tile_q tile_base")
        valid("rt/simd.inc", "ordered_tile_unique",
              z3.Implies(z3.And(first >= 0, r >= first, (r-first)%h == 0, q >= 0, q%w == 0,
                                base >= 0, base%block == 0, r <= i, i < r+h, q <= j, j < q+w,
                                base <= t, t < base+block),
                         z3.And(r == row, q == col, base == depth)), logic=None,
              detail="A live coordinate belongs to a unique row, column and inner panel.")
        old, left, right = [z3.Array("ordered_"+x, z3.IntSort(), z3.Float64()) for x in ("old", "a", "b")]
        def update(index, lhs, rhs):
            return z3.fpAdd(z3.RNE(), old[index], z3.fpMul(z3.RNE(), left[lhs], right[rhs]))
        ordered_step = update((i+r)*n+j+q, (i+r)*k+t, t*n+j+q)
        valid("rt/simd.inc", "ordered_interchange_step",
              z3.And(ordered_step == update(i*n+r*n+(j+q), i*k+r*k+t, t*n+(j+q)),
                     z3.Implies(z3.And(q >= 0, q < w, r >= 0, r < h, i >= 0, j >= 0, j+q < n,
                                       i+r < m, t >= 0, t < k),
                                z3.And((i+r)*n+j+q < m*n, (i+r)*k+t < m*k, t*n+j+q < k*n,
                                       j+q < j+w, (i+r)*n+j+q >= 0))),
              kind="inductive", logic=None, detail="Independent outputs consume t in order with separate product and sum rounding.")
    limit = (2**63-1)//8
    ledger.prove_valid("Data.Matrix", "row_major_indices_and_byte_count",
                       z3.Implies(z3.And(m>0,n>0,m*n<=limit,0<=i,i<m,0<=j,j<n),
                                  z3.And(i*n+j>=0,8*(i*n+j)+8<=m*n*8,8*m*n<2**63)),logic="QF_NIA")
    ledger.prove_valid("Data.Matrix","tile_and_fringe_partition",
                       z3.Implies(z3.And(m>=0,n>=0,0<=i,i<m,0<=j,j<n),
                                  z3.And((i/mr*mr+mr<=m)==(i<m-m%mr),
                                         (j/nr*nr+nr<=n)==(j<n-n%nr),
                                         (i/mr)*mr+i%mr==i,(j/nr)*nr+j%nr==j)),logic=None)
    for name,stride,block in (("a",mr,mc),("b",nr,nc)):
        # i counts whole micro-panels. The row at t and lane j must
        # stay inside that panel and inside the allocated MC/NC by KC.
        offset = (i*k+t)*stride+j
        domain = z3.And(i>=0,(i+1)*stride<=m,m<=block,0<=t,t<k,k<=kc,0<=j,j<stride)
        ledger.prove_valid("rt/simd.inc","packed_"+name+"_aligned_panel_bound",
            z3.Implies(domain, z3.And(offset>=i*k*stride,offset<(i+1)*k*stride,
                                     (i+1)*k*stride<=m*k,m*k<=block*kc)),logic="QF_NIA")
        word = z3.Int("packed_word_"+name)
        ledger.prove_valid("rt/simd.inc","packed_"+name+"_lane_recovery",
            z3.Implies(z3.And(0<=j,j<stride),
                       (word*stride+j)/stride*stride+j==word*stride+j),logic=None)
    # Each packed A lane comes from unpacking row pairs, then selecting
    # the low or high 128-bit halves of the two intermediates.
    regs = [[z3.BitVec("transpose_%d_%d"%(r,c),64) for c in range(4)] for r in range(4)]
    interleaved = {}
    for name,op,u,v in re.findall(r"([xyzw]) = _mm256_unpack(lo|hi)_pd\(r(\d),r(\d)\)",src):
        interleaved[name] = [regs[int(row)][j+(op=="hi")] for j in (0,2) for row in (u,v)]
    packed = []
    for u,v,control in re.findall(r"_mm256_permute2f128_pd\((\w),(\w),(0x\w+)\)",src):
        data = interleaved[u]+interleaved[v]
        for offset in (0,4):
            sel=(int(control,16)>>offset)&15
            require(sel<4,"invalid permute")
            packed.extend(data[2*sel:2*sel+2])
    require(len(packed)==16,"missing transpose")
    ledger.prove_valid("rt/simd.inc","pack_a_4x4_transpose",
        z3.And(*[v==regs[p%4][p//4] for p,v in enumerate(packed)]))
    live = n%nr
    base = n-live
    lane = z3.If(j<live,j,0)
    ledger.prove_valid("rt/simd.inc","fringe_padded_read_and_live_store",
        z3.Implies(z3.And(0<n,n<=nc,live>0,0<=j,j<nr,0<=i,i<mr,k>0,k<=kc),
                   z3.And(0<=base+lane,base+lane<n,base+nr==(n+nr-1)/nr*nr,
                          base+nr<=nc,0<=i*nr+j,i*nr+j<mr*nr,
                          z3.Implies(j<live,z3.And(lane==j,base+j<n)))),logic=None)
    # Expand every encoded product for one scalar of each block. The
    # left operand always comes from A and the right from B.
    params = src.split("params[7][6] = {")[1].split("};")[0]
    pairs = [list(map(int,row.split(","))) for row in re.findall(r"\{([^{}]+)\}",params)]
    require(len(pairs)==7 and all(len(p)==6 and all(0<=p[j]<4 for j in (0,1,3,4))
                                   and p[2] in (-1,0,1) and p[5] in (-1,0,1) for p in pairs),
            "invalid seven-product data")
    aa = z3.Reals("A11 A12 A21 A22")
    bb = z3.Reals("B11 B12 B21 B22")
    a1,a2,a3,a4,a5,a6,a7 = [(aa[u]+s*aa[v])*(bb[x]+r*bb[y]) for u,v,s,x,y,r in pairs]
    real = [a1+a4+(a7-a5),a3+a5,a2+a4,(a1-a2)+(a3+a6)]
    ledger.prove_valid("Data.Matrix","strassen_seven_products_real_ring",
        z3.And(*[z3.simplify(real[2*i+j]==aa[2*i]*bb[j]+aa[2*i+1]*bb[2+j],som=True)
                 for i in range(2) for j in range(2)]),logic=None,
        detail="Real block identity only. multiplyFast permits cancellation and overflow differences.")
    h = (n+7)/8*4
    ledger.prove_valid("rt/simd.inc","strassen_padding_and_quadrant_recovery",
        z3.Implies(z3.And(8<=n,n<=4096,0<=i,i<n),
                   z3.And(h%4==0,0<h,h<=n,n<=2*h,2*h<n+8,
                          z3.If(i<h,i,i-h)<h,z3.If(i<h,i,i-h)>=0,
                          z3.If(i<h,i,h+(i-h))==i, n-h<=h)),logic=None)
    ledger.prove_valid("rt/simd.inc","strassen_reused_workspace",
        z3.Implies(z3.And(0<m,m<=2048,0<=k,k<=1024,0<=i,i<7),
                   z3.And((2+i)*m*m+m*m<=9*m*m,9*m*m+(3+i)*k*k<=9*(m*m+k*k),
                          72*(m*m+k*k)<2**31)),logic="QF_NIA")

    # Fused packing reads each exact half directly with leading
    # dimension 2*m. Offset recovery holds for all four quadrants.
    q = z3.Int("direct_quadrant")
    row, col = q/2*m+i, q%2*m+j
    ledger.prove_valid("rt/simd.inc","direct_quadrant_leading_dimension",
        z3.Implies(z3.And(m>0,m<=2048,0<=i,i<m,0<=j,j<m,0<=q,q<=3),
                   z3.And(0<=row,row<2*m,0<=col,col<2*m,
                          (q/2*m*2*m+q%2*m)+(i*2*m+j)==row*2*m+col,
                          (row*2*m+col)*8<32*m*m)),logic="QF_NIA")
    # Filter the magnitude bits before taking any block sums. This also
    # excludes both infinities and every quiet/signalling NaN payload.
    word = z3.BitVec("seven_input_bits",64)
    ledger.prove_valid("rt/simd.inc","seven_guard_normal_exponent",
        z3.ULE(word & (2**63-1),(1023+490)<<52) ==
        z3.And(z3.Not(z3.fpIsNaN(z3.fpBVToFP(word,z3.Float64()))),
               z3.fpLEQ(z3.fpAbs(z3.fpBVToFP(word,z3.Float64())),
                        z3.FPVal(float(2**490),z3.Float64()))),logic=None)
    # One-sided sweeps change disjoint columns in two disjoint views.
    # This also supplies the size bound for the allocation in the primitive.
    valid = z3.And(2<=n,n<=m,m*n<=limit,n*n<=limit-m*n,0<=i,i<j,j<n)
    ledger.prove_valid("rt/simd.inc","jacobi_disjoint_columns_and_right_block",
        z3.Implies(valid,z3.And((i+1)*m<=j*m,(j+1)*m<=m*n,
                                m*n<=m*n+i*n,(i+1)*n<=j*n,
                                8*(m*n+(j+1)*n)<=8*(m*n+n*n),
                                8*(m*n+n*n)<2**63)),logic="QF_NIA")
    ledger.prove_valid("Data.Matrix","jacobi_views_cover_native_result",
        z3.Implies(valid,z3.And(m*n*8>0,8*(m*n+n*n)-m*n*8==n*n*8,
                                8*n<=n*n*8,n*n*8<=limit*8)),logic="QF_NIA")
    for width in (4,16):
        ledger.prove_valid("rt/simd.inc","jacobi_active_lanes_"+str(width),
            z3.Implies(z3.And(i>=0,i+width<=m,m<=limit),
                       z3.And(i+width<2**63,*[i+d<m for d in range(width)])),logic=None)
    u,v,tangent,cosine,sine,cross = z3.Reals("jac_a jac_b jac_t jac_c jac_s jac_g")
    ledger.prove_valid("Numeric.SVD","norm_downdate_after_rotation",
        z3.Implies(z3.And(cosine*cosine+sine*sine==1,sine==cosine*tangent,
                          cross*(1-tangent*tangent)==tangent*(v-u)),
                   z3.And(cosine*cosine*u-2*sine*cosine*cross+sine*sine*v==u-tangent*cross,
                          sine*sine*u+2*sine*cosine*cross+cosine*cosine*v==v+tangent*cross)),
        logic="QF_NRA",detail="Squared column norms over the reals. Recomputed at each sweep.")

    ledger.prove_valid("rt/simd.inc","jacobi_basis_workspace",
        z3.Implies(z3.And(n>=16,n<=256,n<=m,m<=4096,0<=i,i<n,0<=j,j<n),
                   z3.And(i*n+j<n*n,n*n+2*n+i<n*n+3*n,8*(n*n+3*n)<2**31,
                          8*m*n<2**31,8*(i*m+m)<=8*m*n)),logic="QF_NIA")
    # The panel pool uses the maximum of the two inner and output
    # dimensions. Check both consumers, including final NR padding.
    clipped = lambda x, cap: z3.If(x<cap,x,cap)
    columns = lambda x: (clipped(x,nc)+nr-1)/nr*nr
    storage = lambda r,d,c: clipped(d,kc)*(clipped(r,mc)+columns(c))
    ledger.prove_valid("rt/simd.inc","jacobi_scratch_both_projections",
        z3.Implies(z3.And(n>=48,n<=256,m>=n,m<=4096),
                   z3.And(storage(n,m,n)<=storage(n,m,m),
                          storage(n,n,m)<=storage(n,m,m))),logic="QF_NIA")
    # The projection row i lives at i*m+j. Diagonal normalization
    # cancels when reconstructing one term of U Sigma V^T.
    ledger.prove_valid("Numeric.SVD","projected_column_normalizes",
        z3.Implies(tangent>0, (u/tangent)*tangent*v==u*v),logic=None)
    # If alpha has the opposite sign to the first component a of r,
    # ||r-alpha*e1||^2 = 2*||r||*(||r||+|a|). The implemented
    # normalization gives ||u||^2=2, hence H^2=I for H=I-u*u^T.
    length,a,alpha,scale = z3.Reals("hh_length hh_a hh_alpha hh_scale")
    ledger.prove_valid("Numeric.SVD","householder_normalization",
        z3.Implies(z3.And(length>0,alpha==z3.If(a<0,length,-length),
                          scale*scale*length*(length+z3.Abs(a))==1),
                   scale*scale*(length*length-2*alpha*a+alpha*alpha)==2),
        logic="QF_NRA")
    # u,v denote two entries of the reflector, x,y of G*u, and h=u^T G u.
    x,y,h,g = z3.Reals("hh_x hh_y hh_h hh_ij")
    ledger.prove_valid("Numeric.SVD","householder_symmetric_rank_two",
        z3.And(g-u*(y-v*h/2)-v*(x-u*h/2)==g-u*y-x*v+u*v*h,
               x-u*h-u*(h-2*h)==x),logic="QF_NRA")
    ledger.prove_valid("Numeric.SVD","ql_rotation_normalized",
        z3.Implies(z3.And(length>0,length*length==x*x+y*y,
                          cosine*length==x,sine*length==y),
                   cosine*cosine+sine*sine==1),logic="QF_NRA")

    # The end of a K panel is exactly the next panel's first t. No
    # padded terms occur, even at an incomplete final micro unroll.
    end = z3.If(k-t<kc,k,t+kc)
    ledger.prove_valid("rt/simd.inc","ordered_k_panel_partition",
        z3.Implies(z3.And(k>0,0<=t,t<k),z3.And(t<end,end<=k,end-t<=kc,z3.Or(end==k,end==t+kc))),
        kind="inductive",logic=None)
    # One induction step: select the operands from the packed layout and
    # compare each independent lane with its corresponding scalar dot. FMA
    # has a separate specification, not equality to split rounding.
    a,b = [z3.Array("mat_"+name,z3.IntSort(),z3.Float64()) for name in ("a","b")]
    acc = z3.FP("acc", z3.Float64())
    for fused in (False,True):
        def step(x,y):
            if fused:
                return z3.fpFMA(z3.RNE(),x,y,acc)
            return z3.fpAdd(z3.RNE(),z3.fpMul(z3.RNE(),x,y),acc)
        checks = []
        for r in range(mr):
            for group in range(nr//4):
                for lane in range(4):
                    col = 4*group+lane
                    x = a[(i+r)*k+t]
                    y = b[t*n+(j+col)]
                    checks.append(step(x,y) == step(a[i*k+t+r*k],b[t*n+j+col]))
        ledger.prove_valid("Data.Matrix","lane_step_"+("fma" if fused else "separate"),
                           z3.And(*checks),kind="inductive",logic=None)


def prove_columns(ledger):
    c = z3.BitVec("column_char",8)
    ledger.prove_valid("rt/columns.inc","signed_ascii_digits_and_string_stops",
        z3.And(((c+80) <= -119) == z3.ULE(c-48,9),
               z3.Or(c<32,c==34,c==92) == z3.Or(z3.ULT(c,32),z3.UGE(c,128),c==34,c==92)))
    x = z3.BitVec("column_octets",64)
    # After the first eight fractional digits there may be 1..8 more.
    # The short group is left-padded with zero digits for the SWAR fold.
    checks = []
    for length in range(1,9):
        digits = [z3.Extract(8*i+7,8*i,x) for i in range(length)]
        padded = z3.Concat(*([d-48 for d in reversed(digits)]+[z3.BitVecVal(0,8)]*(8-length)))
        checks.append(z3.Implies(z3.And(*[z3.ULE(d-48,9) for d in digits]),
                                 (x-0x3030303030303030) << (8*(8-length)) == padded))
    ledger.prove_valid("rt/columns.inc","fraction_prefix_and_padding",z3.And(*checks))
    n,i,off,span,prev = z3.Ints("col_n col_i col_off col_span col_prev")
    ledger.prove_valid("rt/columns.inc","literal_comparison_complete_and_in_bounds",
        z3.Implies(z3.And(n>=8,n<16,0<=i,i<n),z3.And(n-8>=0,z3.Or(i<8,i>=n-8))),logic=None)
    ledger.prove_valid("Data.Aeson","ordered_variable_slots_partition_template",
        z3.Implies(z3.And(prev>=0,off>=prev,off<n,span>0,span<=n-off,0<=i,i<n),
                   z3.And(off+span<=n,off+span>prev,
                          z3.PbEq([(i<prev,1),(z3.And(prev<=i,i<off),1),
                                   (z3.And(off<=i,i<off+span),1),(i>=off+span,1)],1))),logic=None)


def run_all(ledger, auditor):
    prove_abi(ledger, auditor)
    prove_base64(ledger)
    prove_matrix(ledger)
    prove_columns(ledger)
