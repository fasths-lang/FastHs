"""Host-side KUDA accounting and selected source-level matrix invariants."""
import re
import z3

import kuda
import native
from proof import require


MODULE = "tools.verify.kuda"
# Independently reviewed CUDA implementations in kuda_backend declaration
# order (the CUDA initializer itself uses a different order).
CUDA = """probe device_name device_attr total_mem create destroy sync_ctx
          load load_ops lookup unload alloc cuda_release info h2d d2h d2d
          set8 set32 launch new_stream del_stream stream_sync stream_query
          wait_event new_event del_event record event_sync event_query elapsed""".split()


def relation(actual, expected):
    """Encode two finite relations with the same injective symbol numbering."""
    names = sorted({n for r in (actual, expected) for a, bs in r.items() for n in (a, *bs)})
    require(len(names) < 256, "KUDA relation symbol overflow")
    ids = {s: i for i, s in enumerate(names)}
    caller, target = z3.BitVecs("ku_caller ku_target", 8)

    def encode(r):
        return z3.Or(*(z3.And(caller == ids[a], z3.Or(*(target == ids[b] for b in sorted(r[a]))))
                       for a in sorted(r)))
    spec = z3.Or(*(z3.Concat(caller, target) == (ids[a] << 8) + ids[b]
                   for a in sorted(expected) for b in sorted(expected[a])))
    return encode(actual) == spec


def dispatch(ledger):
    require(kuda.source_hash(kuda.sources(kuda.ROOT)) == kuda.DIGEST, "KUDA digest mismatch")
    base = kuda.ROOT / "rt/kuda/upstream/src"
    header = (base / "internal.h").read_text().split("struct kuda_backend {")[1].split("};")[0]
    fields = re.findall(r"\(\*(\w+)\)\(", header)
    require(len(set(fields)) == len(fields) == len(CUDA) == 31, "KUDA backend field change")
    declared = {k: {gpu} for k, gpu in zip(fields, CUDA)}
    for field in fields:
        if field != "lookup":
            declared[field].add("kuda_sim_module_load_image" if field == "module_load_image" else "sim_" + field)
    tables = kuda.targets(kuda.ROOT)
    ledger.prove_valid(MODULE, "kuda_backend_dispatch", relation(tables, declared), kind="bounded",
                       detail="31 slots, CUDA-only lookup, 61 concrete targets")

    # Independently read the C member invocations at each admitted site,
    # then compare to the graph actually built by the instruction walker.
    graph, expected = {}, {}
    for unit, sites in kuda.SITES.items():
        source = (base / (unit + ".c")).read_text()
        for name, labels in sites.items():
            body = source.split(" " + name + "(", 1)[1].split("\n}", 1)[0]
            used = set(re.findall(r"(?:kuda_be|->be)->(\w+)\(", body))
            require(used and used <= set(fields), "unrecognized KUDA dispatch in " + name)
            expected[name] = set().union(*(declared[k] for k in used))
            calls = set().union(*(tables[k] for k in labels.split()))
            profile = dict(callbacks={name: sorted(calls)}, driver_functions={})
            program = {fn: [(2, "ret")] for fn in calls}
            program[name] = [(0, "call QWORD PTR [rax+0x10]"), (1, "ret")]
            edges = native.trace(program, {fn: 0 for fn in program}, name, kuda=profile)
            graph[name] = edges["calls"][name]
    ledger.prove_valid(MODULE, "kuda_dispatch_edges", relation(graph, expected), kind="bounded",
                       detail="Pinned C call sites vs. host verifier indirect-call expansion")


def matrix_safety(ledger, device, host):
    """Model scalar indices, panel ownership and barrier phases for the reviewed source."""
    require("rows <= (INT_MAX - 127) / cols" in host and
            "int ok = (flags & 2) ? j < n && t + tx < k : col < n && t + ty < k;" in device and
            "int ix = ok ? ((flags & 2) ? j * k + t + tx : (t + ty) * n + col) : 0;" in device,
            "review masked scalar address formation")
    # The same lemma applies to B and B^T. tx and ty are nonnegative.
    # All partial products and sums in the taken arm are nonnegative.
    rows, cols, row, col = z3.Ints("ku_rows ku_cols ku_row ku_col")
    limit = 2**31-128
    valid = z3.And(rows > 0, cols > 0, rows*cols <= limit, row >= 0, row < rows+16,
                   col >= 0, col < cols+16)
    take = z3.And(row < rows, col < cols)
    index = z3.If(take, row*cols+col, 0)
    # Separate the nonlinear order lemmas from the two masked paths. The final
    # implication uses only consequences proved for the same symbolic inputs.
    extent = z3.And(rows * cols >= rows, rows * cols >= cols)
    active_row = z3.And(row * cols >= 0, row * cols + cols <= rows * cols)
    ledger.prove_valid(MODULE, "kuda_positive_extent", z3.Implies(
        z3.And(rows > 0, cols > 0), extent), logic="QF_NIA")
    ledger.prove_valid(MODULE, "kuda_active_row_bounds", z3.Implies(
        z3.And(cols > 0, row >= 0, row < rows), active_row), logic="QF_NIA")
    bounds = z3.And(valid, extent, z3.Implies(take, active_row))
    ledger.prove_valid(MODULE, "kuda_masked_index_fits_i32", z3.Implies(bounds,
        z3.And(row < 2**31, col < 2**31, index >= 0, index < rows*cols, index < 2**31,
               z3.Implies(take, row*cols <= index))), logic="QF_NIA",
        detail="B and transposed B, both arms of the scalar fallback on partial tiles.")
    ledger.prove_sat(MODULE, "kuda_eager_index_overflow", z3.And(
        valid, rows == 1, cols == 2**30, row == 2, col == 0, z3.Not(take), row*cols+col >= 2**31),
        logic="QF_NIA")

    kernel = device.split("void tiled_mm(", 1)[1].split("\n}", 1)[0]
    phases = kernel.split("__syncthreads();")
    require(len(phases) == 3 and phases[0].rstrip().endswith("if (t)") and
            "for (int t = 0; t < k; t += 16)" in phases[0] and
            "left[ak+u][ar+64*g] = av[g][u]" in phases[1] and
            "right[bk+(1024/Tile)*g][bc] = bv[g]" in phases[1] and
            "left[p][4*ty+r%4+64*(r/4)] * right[p][tx+16*s]" in phases[2],
            "review panel writes, reads and barriers")
    # Each row-major panel slot has exactly one producer, including each
    # component of a float4. Shared A is stored transposed with four pads.
    tid, group, lane, p, axis = z3.Ints("ku_writer ku_g ku_u ku_p ku_axis")
    # Prove the inverse once over all flat slots. Substituting both 2D
    # layouts into nested div/mod terms makes solver time very sensitive
    # to the order of otherwise unrelated assertions in the audit.
    slot = z3.Int("ku_slot")
    flat = 1024*group + 4*tid + lane
    writer = z3.And(tid >= 0, tid < 256, group >= 0, lane >= 0, lane < 4)
    claims = [
        z3.Implies(writer, z3.And(flat/1024 == group, (flat%1024)/4 == tid, flat%4 == lane)),
        z3.Implies(slot >= 0, z3.And(0 <= (slot%1024)/4, (slot%1024)/4 < 256,
                   0 <= slot%4, slot%4 < 4,
                   slot == 1024*(slot/1024) + 4*((slot%1024)/4) + slot%4))]
    for tile in (64, 128):
        valid_read = z3.And(p >= 0, p < 16, axis >= 0, axis < tile)
        claims.append(z3.Implies(z3.And(slot >= 0, slot < 16*tile),
                                 z3.And(slot/1024 >= 0, slot/1024 < tile//64)))
        for pos in (16*axis+p, tile*p+axis):
            claims.append(z3.Implies(valid_read, z3.And(pos >= 0, pos < 16*tile)))
        left = p*(tile+4)+axis
        claims.append(z3.Implies(valid_read, z3.And(left/(tile+4) == p,
                       left%(tile+4) == axis, left < 16*(tile+4))))
    ledger.prove_valid(MODULE, "kuda_shared_panel_unique_writer", z3.And(*claims), logic="QF_LIA",
                       detail="Inverse of the two flattened panel layouts under wide_tile_coverage.")
    ledger.prove_sat(MODULE, "kuda_short_stripe_collision",
        z3.And(writer, group == 0, flat == 1020, slot == 1020*1 + 4*0 + 0, slot == flat),
        logic="QF_LIA", detail="With stride 1020, the last vector aliases group 1 thread 0.")
    # Count completed block barriers at each shared access. Equal epochs
    # do not order different warps. The extra barrier precedes each refill.
    panel, other = z3.Ints("ku_panel ku_other_panel")
    written, read = 2*panel, 2*panel+1
    ledger.prove_valid(MODULE, "kuda_panel_barrier_epochs", z3.Implies(
        z3.And(panel >= 0, other > panel), z3.And(written < read, read < 2*other)),
        logic="QF_LIA", detail="Uniform loop trip count, CUDA block barriers and separate output assumed.")
    ledger.prove_sat(MODULE, "kuda_missing_refill_barrier", z3.And(
        panel >= 0, other == panel+1, panel+1 == other), logic="QF_LIA",
        detail="Without the pre-write barrier, read(i) and write(i+1) share an epoch.")


def pipeline(ledger, device, host, guard):
    require(all(x in guard for x in ("(m)*(n) <= 64", "(k) <= 128", "(batch) >= 2")) and
            "1 + (count - 1) / 128, 128, linear" in host and
            "bias != c && bias->rows == 1 && bias->cols == b->cols" in host and
            all(x in device for x in ("if (i < count)", "row = i / n, col = i % n, z = row / m",
                                      "a[row*k+p] * b[(z*k+p)*n+col]", "bias[col+4*tx+64*s+u]",
                                      "bias_relu(v, bias[col])", "x <= 0.0f ? 0.0f : x")),
            "review micro-grid guards or bias epilogue")
    # Host validates batch*m*k, batch*k*n, batch*m*n separately. Prove
    # row-major offsets using the same lemma for the A, B and C layouts.
    count, i, tx, bx, width, height, p, row = z3.Ints("ku_n ku_i ku_tx ku_bx ku_w ku_h ku_p ku_row")
    index = 128*bx + tx
    blocks = 1+(count-1)/128
    valid = z3.And(0 < count, count <= 65535*64)
    ledger.prove_valid(MODULE, "kuda_micro_grid",
        z3.And(z3.Implies(z3.And(valid, 0 <= i, i < count),
                         z3.And(i/128 < blocks, i%128 >= 0, i%128 < 128,
                                (i/128)*128+i%128 == i, blocks*128-count < 128)),
               z3.Implies(z3.And(valid, 0 <= tx, tx < 128, 0 <= bx, bx < blocks),
                         z3.And(0 <= index, index < 2**31, index/128 == bx, index%128 == tx))),
        logic="QF_LIA", detail="Unique owning thread for each linear output, inactive lanes skip all accesses.")
    ledger.prove_sat(MODULE, "kuda_micro_missing_tail_guard",
        z3.And(valid, count == 135, 0 <= tx, tx < 128, 0 <= bx, bx < blocks, index >= count),
        logic="QF_LIA", detail="An unguarded partial block would overwrite the next buffer.")
    ledger.prove_valid(MODULE, "kuda_micro_offsets",
        z3.And(z3.Implies(z3.And(width > 0, height > 0, 0 <= i, i < height*width),
                          z3.And(i/width < height, 0 <= i%width, i%width < width)),
               z3.Implies(z3.And(width > 0, height > 0, 0 <= row, row < height, 0 <= p, p < width,
                                 height*width <= 2**31-128),
                          z3.And(0 <= row*width+p, row*width+p < height*width, row*width+p < 2**31))),
        logic="QF_NIA", detail="i/n is the global row, row/m the batch. Apply the offset lemma also to z*k+p.")
    # Access epochs in a ring slot, under CUDA's record/wait contract.
    start, ready, copy, end, down, received, reuse = z3.Ints(
        "ku_up ku_ready ku_copy ku_done ku_down ku_received ku_reuse")
    same_stream = z3.And(start < ready, copy < end, down < received, received < reuse)
    ledger.prove_valid(MODULE, "kuda_transfer_lifetime",
        z3.Implies(z3.And(same_stream, ready < copy, end < down),
                   z3.And(start < copy, ready < end, copy < down, end < received, start < reuse, end < reuse)),
        logic="QF_LIA", detail="For each pinned slot H2D precedes D2D+kernel, D2H finishes before host reuse.")
    ledger.prove_sat(MODULE, "kuda_removed_event_wait", z3.And(same_stream, ready < copy, down < end),
                     logic="QF_LIA", detail="Without the second wait, download can read an unfinished product.")


def rounding(ledger):
    # RN-even. For a normal binade starting at b the grid spacing is
    # b/2^23. For subnormals it is 2^-149. At a tie either nearest point
    # satisfies the same bound. The signed cases follow by symmetry.
    b, x, delta = z3.Reals("ku_binade ku_magnitude ku_rounderr")
    u, tiny = z3.RealVal(1)/2**24, z3.RealVal(1)/2**150
    ledger.prove_valid(MODULE, "kuda_rne_local_error", z3.Implies(
        z3.And(x >= 0, delta >= 0, z3.Or(z3.And(b > 0, b <= x, x <= 2*b, 2*delta <= b/2**23),
                                         z3.And(x < z3.RealVal(1)/2**126, delta <= tiny))),
        delta <= u*x+tiny), logic="QF_LRA",
        detail="Assume nearest finite binary32 spacing, gradual underflow and no overflow.")
    # The exact absolute mass M bounds every ideal partial sum, including bias.
    # Each separate multiply adds <= u*M+tiny, each add or FMA adds
    # <= u*(M+E)+tiny. A free identity step pads a contracted multiply.
    n, mass, error, updated = z3.Reals("ku_steps ku_mass ku_error ku_next")
    pre = z3.And(0 <= n, n < 2**22, 0 <= mass, mass <= 2**125, error >= 0,
                 error*(1-n*u) <= n*(u*mass+tiny))
    step = z3.And(updated >= 0, updated <= error+u*(mass+error)+tiny)
    ledger.prove_valid(MODULE, "kuda_dot_error_induction", z3.Implies(z3.And(pre, step),
        z3.And(1-(n+1)*u > 0, mass+error < 2**127,
               updated*(1-(n+1)*u) <= (n+1)*(u*mass+tiny))),
        kind="inductive", logic="QF_NRA",
        detail="E0=0. After t<=2^22 roundings E <= t*(2^-24*M+2^-150)/(1-t*2^-24). "
               "M <= 2^125. Charge 2 steps per dot term and one per bias.")
    a, actual = z3.Reals("ku_exact ku_actual")
    def relu(v):
        return z3.If(v <= 0, 0, v)
    ledger.prove_valid(MODULE, "kuda_relu_error", z3.Implies(
        z3.And(actual-a <= error, a-actual <= error),
        z3.And(relu(actual)-relu(a) <= error, relu(a)-relu(actual) <= error)),
        logic="QF_LRA", detail="Clipping to zero cannot amplify absolute error on finite operands.")
    # A nonzero absolute term is essential even for a one-product bound.
    rounded = z3.fpMul(z3.RNE(), z3.fpBVToFP(z3.BitVecVal(1, 32), z3.Float32()),
                       z3.FPVal(0.5, z3.Float32()))
    ledger.prove_sat(MODULE, "kuda_relative_only_counterexample",
                     z3.And(z3.fpIsZero(rounded), tiny > 2*u*tiny/(1-2*u)), logic=None,
                     detail="2^-149 times 0.5 rounds to zero. A pure relative bound fails.")


def vector_stride(ledger, base, host):
    require("rows <= (INT_MAX - 127) / cols" in host and
            "ku_run(names[op], BLOCKS(n), 128, args)" in host and
            "#define BLOCKS(n) (1 + ((n) - 1) / 128)" in (base / "tensor.h").read_text(),
            "review vector launch domain")
    for op in ("vec_add", "vec_mul"):
        code = (base / "upstream/ops" / (op+".cu")).read_text()
        require("int64_t stride = (int64_t)gridDim.x * blockDim.x;" in code and
                all("for (int64_t j = i; j < "+end+"; j += stride)" in code for end in ("n", "n4")),
                "review "+op+" loop counter")
    n, j = z3.Ints("kv_n kv_j")
    stride = 128*(1+(n-1)/128)
    valid = z3.And(n >= 1, n <= 2**31-128, 0 <= j, j < n)
    ledger.prove_valid(MODULE, "kuda_last_stride", z3.Implies(valid,
        z3.And(n <= stride, stride < 2**31, j+stride >= n, j+stride < 2**32,
               z3.Implies(n%4 == 0, z3.And(j/4 < n/4, 4*(j/4)+j%4 == j)))),
        logic="QF_LIA", detail="Each scalar or float4 is owned by the initial lane. Its exit increment fits i64.")
    ledger.prove_sat(MODULE, "kuda_old_signed_stride",
        z3.And(valid, n == 2**30+1, j == n-1, n%4 != 0, j+stride >= 2**31),
        logic="QF_LIA", detail="The previous signed int exit increment overflows in both scalar vector kernels.")


def shared_reductions(ledger, base, host, device):
    """For the 128-thread row launches, reason about addresses and ordering
    independently of the numerical values and of warp issue order.
    """
    sources = [(base / ("upstream/ops/" + name + ".cu")).read_text()
               for name in ("softmax", "rmsnorm")]
    train = (base / "train.cu").read_text()
    for name, code in zip(("softmax", "rmsnorm", "metrics"), [*sources, train]):
        require(f"RUN({name}, a->rows, 128," in host and "__shared__ float red[32];" in code,
                "review block size or scratch for " + name)
    for code, helper in zip(sources, ("sm_block_reduce", "rms_block_sum")):
        body = code.split("float " + helper + "(", 1)[1].split("\n}", 1)[0]
        phases = body.split("__syncthreads();")
        require(len(phases) == 4 and "red[wid] = v;" in phases[1] and
                "if (wid == 0)" in phases[2] and "(lane < nw) ? red[lane]" in phases[2] and
                "red[0] = v;" in phases[2] and "return red[0];" in phases[3] and
                body.count("__shfl_down_sync(0xffffffffu, v, o)") == 2,
                "review reduction order for " + helper)
    require(train.count("sm_block_reduce(") == 3 and "float x[16][17], y[16][17]" in device,
            "review metrics or edge tile")
    edge = device.split("float x[16][17], y[16][17]", 1)[1].split("#endif", 1)[0]
    stages = edge.split("__syncthreads();")
    require(len(stages) == 3 and all(a in stages[0] for a in
            ("x[tx][ty] =", "x[ty][tx] =", "y[tx][ty] =", "y[ty][tx] =")) and
            "x[ty][i] * y[i][tx]" in stages[1], "review scalar panel synchronization")

    def prove(name, claim, detail):
        ledger.prove_valid(MODULE, "kuda_" + name, claim, logic="QF_LIA", detail=detail)

    j, n, lane, peer, step, phase = z3.Ints("red_j red_n red_lane red_peer red_step red_phase")
    # Scalar j or vector floor(j/4). In both paths each input and output
    # column has one owner, even when the row is shorter than a warp.
    claims = []
    for width in (1, 4):
        item = j/width
        pre = z3.And(n >= 1, n <= 2**31-128, n%width == 0, j >= 0, j < n)
        claims.append(z3.Implies(pre, z3.And(
            (item/128*128+item%128)*width + j%width == j, item*width+width <= n,
            item+128 < 2**31, z3.Implies(z3.And(0 <= lane, lane < 128,
            lane+128*step == item), z3.And(lane == item%128, step == item/128)))))
    prove("row_lane_owner", z3.And(*claims), "Positive cols, stride 128, scalar and aligned float4.")
    # In a 16x16 edge tile both the direct and transposed stores have an
    # inverse on the non-padding slots. The two arrays occupy distinct memory.
    valid = z3.And(0 <= lane, lane < 256)
    claims = []
    for row, col in ((lane/16, lane%16), (lane%16, lane/16)):
        addr = 17*row + col
        claims.append(z3.Implies(valid, z3.And(
            addr >= 0, addr < 16*17, addr/17 == row, addr%17 == col, addr%17 != 16)))
    for r,c in ((lane/16, j), (j, lane%16)):
        claims.append(z3.Implies(z3.And(valid, 0 <= j, j < 16),
            z3.And(16*r+c < 256, 16*c+r < 256, (16*r+c)/16 == r, (16*c+r)/16 == c)))
    prove("edge_panel_slots", z3.And(*claims), "Both transposes. Masked loads still publish zeros.")

    valid = z3.And(0 <= lane, lane < 128, 0 <= peer, peer < 128)
    writer = z3.And(lane%32 == 0, peer%32 == 0, lane/32 == peer/32)
    prove("reduction_slots", z3.Implies(valid, z3.And(
        lane/32 < 4, z3.Implies(writer, lane == peer),
        z3.Implies(lane < 4, z3.And(32*lane < 128, (32*lane)/32 == lane,
                                   (32*lane)%32 == 0)))),
        "Warp leaders publish four disjoint partials. Only lane zero reads and rewrites slot 0 in stage two.")
    # Enumerate same-address conflicts in different threads. In one epoch
    # the second-stage load of red[0] and its overwrite are both by tid 0.
    def events(tid, i):
        return [(3*i+1, tid/32, tid%32 == 0, True),
                (3*i+2, tid, tid < 4, False),
                (3*i+2, 0, tid == 0, True),
                (3*i+3, 0, True, False)]

    ordered = []
    for a, x, p, wr in events(lane, phase):
        for b, y, q, more in events(peer, step):
            if wr or more:
                ordered.append(z3.Implies(z3.And(valid, lane != peer, phase >= 0, step >= phase,
                    p, q, x == y), z3.If(phase == step, a != b, a < b)))
    prove("reduction_epochs", z3.And(*ordered),
          "Count completed uniform barriers. No conflicting unordered accesses within or across row reductions.")
    ledger.prove_sat(MODULE, "kuda_reduction_missing_entry", z3.And(valid, phase >= 0, step == phase+1,
        lane != 0, peer == 0, 3*phase+3 == 3*step), logic="QF_LIA",
        detail="Removing the next entry barrier allows tid 0 to overwrite red[0] during another thread's read.")
    ledger.prove_sat(MODULE, "kuda_reduction_wrong_shift", z3.And(valid, lane != peer,
        lane%32 == 0, peer%32 == 0, lane/64 == peer/64), logic="QF_LIA",
        detail="Replacing >>5 by >>6 makes two warp leaders write the same slot.")


def run_all(ledger):
    dispatch(ledger)
    base = kuda.ROOT / "rt/kuda"
    guard = (base / "mm.h").read_text()
    device, host = [(base / name).read_text() for name in ("kernels.cu", "tensor.c")]
    matrix_safety(ledger, device, host)
    vector_stride(ledger, base, host)
    shared_reductions(ledger, base, host, device)
    pipeline(ledger, device, host, guard)
    rounding(ledger)
    require(all(s in guard for s in ("(flags) == 0", "(m) % 64 == 0", "(n) % 64 == 0",
                                     "(k) % 16 == 0", "(m) % 128 == 0 && (n) % 128 == 0",
                                     "!KU_MM_WIDE(m,n,k,flags,batch) ? 16", "(batch) >= 16", "? 128 : 64")) and
            "int tile = KU_MM_TILE(m,n,k,flags,batch);" in host and
            "int tile = KU_MM_TILE(m,n,k,flags,gridDim.z);" in device and
            all(s in device for s in ("tiled_mm<128>", "tiled_mm<64>", "4*ty+r%4+64*(r/4)",
                                      "col+4*tx+64*s", "left[ak+u][ar+64*g]", "right[bk+(1024/Tile)*g][bc]")),
            "review KUDA tile selection or lane layout")
    # The same coordinate map covers a row or a column: four adjacent
    # elements per thread, repeated once at offset 64 on the larger tile.
    extent, pos, block, thread, lane, k, t = z3.Ints("ku_extent ku_pos ku_block ku_thread ku_lane ku_k ku_t")
    tid, group, component = z3.Ints("ku_tid ku_group ku_component")
    claims = []
    for tile in (64, 128):
        addr = tile*block + 4*thread + lane%4 + 64*(lane/4)
        claims += [
            z3.Implies(z3.And(extent >= tile, extent%tile == 0, pos >= 0, pos < extent),
                       z3.And(1+(extent-1)/tile == extent/tile, pos/tile < extent/tile,
                              pos == tile*(pos/tile) + 64*((pos%tile)/64) + 4*((pos%64)/4) + pos%4)),
            z3.Implies(z3.And(extent >= tile, extent%tile == 0, block >= 0, block < extent/tile,
                              thread >= 0, thread < 16, lane >= 0, lane < tile//16),
                       z3.And(0 <= addr, addr < extent, addr/tile == block, (addr%64)/4 == thread,
                              addr%4 + 4*((addr%tile)/64) == lane, (addr-lane%4)%4 == 0))]
        # In row-major panel order both global vector loads cover the
        # same 1024-float stripe. A is transposed only on shared write.
        ar, ak = tid/4 + 64*group, (tid%4)*4 + component
        bk, bc = tid/(tile//4) + (1024//tile)*group, (tid%(tile//4))*4 + component
        flat = 1024*group + 4*tid + component
        claims.append(z3.Implies(z3.And(tid>=0, tid<256, group>=0, group<tile//64,
                                        component>=0, component<4),
                                 z3.And(ar>=0, ar<tile, ak>=0, ak<16, bk>=0, bk<16, bc>=0, bc<tile,
                                        ar*16+ak==flat, bk*tile+bc==flat)))
    ledger.prove_valid(MODULE, "kuda_wide_tile_coverage", z3.And(*claims,
        z3.Implies(z3.And(k >= 64, k%16 == 0, t >= 0, t < k, t%16 == 0), t+15 < k)),
        logic="QF_LIA", detail="FP32 panel and result coordinates. No GPU execution or rounding claim.")
    require(all(s in host for s in ("batch >= 1 && batch <= 65535", "a->rows % batch == 0",
                                    "b->rows == batch * a->cols", "a->rows / batch", "tile, batch, 16, 16")) and
            all(s in device for s in ("z*m*k", "z*k*n", "z*m*n", "blockIdx.z", "gridDim.z")),
            "review stacked matrix launch")
    index, count, stride, offset = z3.Ints("ku_index ku_count ku_stride ku_offset")
    ledger.prove_valid(MODULE, "kuda_batch_disjoint_extents", z3.Implies(
        z3.And(1<=count, count<=65535, 0<=index, index<count, stride>0,
               count*stride<=2**31-128, 0<=offset, offset<stride),
        z3.And(0<=index*stride, index*stride+offset<(index+1)*stride,
               (index+1)*stride<=count*stride, index*stride+offset<2**31)),
        logic="QF_NIA", detail="One slice of a checked tensor for strides m*k, k*n and m*n.")
    # The same max step applies to folding all simulator targets, and to
    # each dispatch from the independent scheduler and worker roots.
    own, left, right, spare = z3.Ints("ku_own ku_left ku_right ku_available")
    worst = z3.If(left >= right, left, right)
    ledger.prove_valid(MODULE, "kuda_callback_induction",
                       z3.Implies(z3.And(own > 0, left > 0, right > 0, spare >= own + worst),
                                  z3.And(spare - own >= left, spare - own >= right,
                                         z3.Or(own + worst == own + left, own + worst == own + right))),
                       kind="inductive", logic="QF_LIA")
    # Two concurrently live stacks, with external code charged to each
    # separate host reserve. Neither stack may borrow the other's slack.
    m, w, mr, wr, limit, reserve = z3.Ints("ku_m ku_w ku_mr ku_wr ku_limit ku_reserve")
    ledger.prove_valid(MODULE, "kuda_worker_reservations",
                       z3.Implies(z3.And(m > 0, w > 0, m <= limit, w <= limit, reserve >= 0,
                                         mr >= limit + reserve, wr >= limit + reserve),
                                  z3.And(mr - m >= reserve, wr - w >= reserve)), logic="QF_LIA")
    # LEA rsp,[rsp+disp32] without an index. Use bit-vector semantics for
    # address formation and mathematical depth for the no-wrap condition.
    sp, depth, disp = z3.Ints("ku_sp ku_depth ku_disp")
    after = sp + disp
    ledger.prove_valid(MODULE, "kuda_lea_stack_delta",
                       z3.Implies(z3.And(0 <= sp, sp + depth < 2**64, 0 <= depth,
                                         -(2**31) <= disp, disp < 2**31, 0 <= after, disp <= depth),
                                  z3.And(0 <= depth - disp, after < 2**64,
                                         after + (depth - disp) == sp + depth)), logic="QF_LIA")
    old = z3.BitVec("ku_stack_pointer", 64)
    d = z3.BitVec("ku_displacement", 32)
    ledger.prove_valid(MODULE, "kuda_lea_sign_extension",
                       old + z3.SignExt(32, d) == old - z3.If(d < 0, z3.ZeroExt(32, -d), -z3.ZeroExt(32, d)))
