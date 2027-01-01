"""Interface, loop bounds and real-arithmetic properties of the linear kernels.

verify_kernels checks the actual LLVM calls, including the four list spans,
in both MIR configurations. No floating-point convergence premise is inferred
from these exact algebraic identities.
"""
import re
import z3 as z

from compiler_bridge import ROOT
from proof import require


def signatures(ledger):
    mir = (ROOT/"src/Fhs/MirCheck.hs").read_text()
    effects = (ROOT/"src/Fhs/EffectPrim.hs").read_text().split("runtimeEffect p\n  |", 1)[1]
    tags = {"Int": 1, "Str": 2, "[Int]": 3, "[Double]": 4}

    def declared(path, name):
        s = (ROOT/path).read_text()
        found = re.findall(r"^"+name+r" :: (.*)$", s, re.M)
        require(len(found) == 1, "unique declaration "+name)
        return [tags[t] for t in found[0].split(" -> ")]

    def check(name, hs, actual, spec):
        require(len(hs) == len(actual) == len(spec), "arity "+name)
        params = [z.Int(name+"_type_"+str(k)) for k in range(len(spec))]
        def matches(types):
            return z.And(*[a == b for a, b in zip(types, params)])
        ledger.prove_valid("Fhs.MirCheck", name+"_signature",
                           z.And(matches(actual) == matches(hs), matches(actual) == matches(spec)),
                           logic=None)
        masks = [int(block.split(" = PrimKnown ", 1)[1].split()[0])
                 for block in effects.split("\n  |") if 'namedOperation p "fast.'+name+'"' in block]
        require(len(masks) == 1, "unique runtime classification "+name)
        ctx = z.BitVec(name+"_ctx", 64)
        ledger.prove_valid("Fhs.EffectPrim", name+"_no_external_effects", (ctx | masks[0]) == ctx)

    dense = re.findall(r'strEq p "fast.schurF64" then Just \(\[([^]]+)\], (\w+)\)', mir)
    require(len(dense) == 1, "Schur MIR signature")
    actual = [tags[t[1:]] for t in dense[0][0].split(", ") + [dense[0][1]]]
    check("schurF64", declared("lib/Data/Matrix.hs", "schurBytes"), actual, [1]*4+[2, 2])

    block = mir.split('else if strEq p "fast.sparseF64" then', 1)[1].split("else if", 1)[0]
    pattern = re.search(r"\[([^]]+)\] ->\s*(.*?)\s*_ -> False", block, re.S)
    require(pattern is not None, "sparse MIR case")
    types = re.findall(r"contains (\w+) (MInt|\(MFloat F64\))", pattern[2])
    words = re.findall(r"mtyEq \(mvTy dst\) \(MList (\w+)\)", pattern[2])
    require(len(types) == 4 and len(dict(types)) == 4 and len(words) == 1, "sparse layout constraints")
    arguments = pattern[1].split(", ") + ["MList "+words[0]]
    slots = {"MList "+name: 3 if typ == "MInt" else 4 for name, typ in types}
    slots["MInt"] = 1
    check("sparseF64", declared("lib/Numeric/Sparse.hs", "sparseKernel"),
          [slots[arg] for arg in arguments], [1]*4+[3, 3, 4, 4, 4])


def run_all(ledger):
    signatures(ledger)
    module = "rt/linear.inc"
    source = (ROOT/module).read_text()
    for term in ("n>INT64_MAX/16/(n+1)", "n>INT64_MAX/8192", "len>budget-total",
                 "end-start>i+1", "p[i+1]>z", "lin_check(a,x,b,tol)",
                 "f+j+1,column,ell,i-k", "i<=n-5", "k<hi-1"):
        require(term in source, "review bounds for "+term)

    def law(label, claim):
        ledger.prove_valid(module, label, claim, logic=None)

    both, given = z.And, z.Implies
    i, j, k, n, hi, start, end, width, budget = z.Ints(
        "ln_i ln_j ln_k ln_n ln_hi ln_start ln_end ln_width ln_budget")
    law("hessenberg_two_views_and_scratch", given(
        both(n >= 3, n*(n+1) <= (2**63-1)//16, i >= 0, i < n*n, j >= 0, j < 2*n),
        both(i+n*n < 2*n*n, 2*n*n+j < 2*n*(n+1), 16*n*(n+1) < 2**63)))
    law("francis_three_rows_and_right_tail", given(
        both(0 <= k, k < hi-1, hi < n, 0 <= i, i <= hi, 0 <= j, j+4 <= n),
        both(0 <= i*n+k, i*n+k+2 < n*n, (k+2)*n+j+3 < n*n)))
    law("avx_stencil_neighbor_loads", given(
        both(1 <= i, i <= n-5, 0 <= j, j < 4),
        both(i+j-1 >= 0, i+j+1 < n)))
    law("encoded_forward_list_length", given(
        both(0 < n, n <= (2**63-1)//8192, z.Or(i == 0, i == 1)),
        both((2*n+i)/2 == n, (2*n+i) < 2**63, 8*n*7 < 2**63)))
    # After eliminating column k, every neighbor of k is joined to
    # every other neighbor. Assume the profile of row k+1 is dense
    # from j through k, and that i has reached k. Extend i's prefix by
    # one column, preserving all earlier entries and the left boundary.
    old = z.Array("ln_reached", z.IntSort(), z.BoolSort())
    col = z.Int("ln_col")
    linked = both(j <= k, z.Select(old, k))
    new = z.Or(z.Select(old, col), both(col == k+1, linked))
    law("skyline_reach_induction", given(
        both(0 <= start, start <= k, k+1 < i, 0 <= j, j < k+1,
             z.Select(old, k), z.Select(old, col) == both(start <= col, col <= k)),
        new == both(start <= col, col <= k+1)))
    law("skyline_strict_lower_budget", given(
        both(0 <= k, k <= budget, 0 <= width, width <= budget-k, budget < 2**63),
        both(k+width <= budget, k+width < 2**63)))
    ix = end-1-(i-k)
    law("skyline_outer_product_updates_only_suffix", given(
        both(i > k, k >= 0, i <= k+width, ix >= start, start >= 0, j >= 0, j < i-k),
        both(ix+1+j < end, ix+1+j > ix, j < width, i-k-1 < width, i-k-1 >= 0)))
    length = end-start-1
    law("profile_triangular_solve_prefix", given(
        both(i >= 0, i < n, end > start, end-start <= i+1, j >= 0, j < length),
        both(0 <= i-length+j, i-length+j < i, start+j < end-1)))
    a,b,c,d,u,v,w,x,y,t = z.Reals("ln_a ln_b ln_c ln_d ln_u ln_v ln_w ln_x ln_y ln_t")
    proj = a+u*b+v*c
    # Compute the change in squared norm as an exact polynomial. For
    # tau*(1+u^2+v^2)=2 this vanishes for every three-vector.
    delta = (a-t*proj)**2 + (b-t*u*proj)**2 + (c-t*v*proj)**2 - a*a-b*b-c*c
    law("three_row_householder_norm", delta == t*proj**2*(t*(1+u*u+v*v)-2))
    law("householder_tail_annihilation", given(
        both(a+d != 0, d != 0, d*d == a*a+b*b+c*c, u*(a+d) == b, v*(a+d) == c),
        both(d*a-(a+d)*proj == -d*d, d*b == (a+d)*u*proj, d*c == (a+d)*v*proj)))
    law("ldl_right_looking_rank_one", given(
        both(d > 0, u*d == x, v*d == y),
        both(a-u*y == a-d*u*v, a-u*y == a-v*x)))
    law("cg_fused_step", given(b == a-d*x, (b-t*d*y) == a-d*(x+t*y)))
    law("bicgstab_in_place_second_step", given(
        b == a-d*x, b-w*d*b == a-d*(x+w*b)))
    law("normalized_absolute_residual", given(
        both(t > 0, a == u*t, b == v*t), (u*u+v*v <= 1) == (a*a+b*b <= t*t)))
