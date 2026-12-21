"""Guarded packed integer loops. Shared storage includes sliced and identical views."""
from math import gcd

import z3

from compiler_bridge import ROOT, compile_ir
from ir_safety import parse_module, verify_ir_safety
from proof import require
from symexec import SymbolicExecutor


def operation(mode, a, b):
    return (a, a+b, a-b, a^b, a&b, a|b, a*b)[mode]


def laws(ledger):
    valid = ledger.prove_valid
    lo, hi, off, n, i, j, width = z3.Ints("z_lo z_hi z_off z_n z_i z_j z_width")
    s,t,u,v,d,p,q = z3.Ints("z_s z_t z_u z_v z_d z_p z_q")
    valid("Fhs.MirAlgebra","zip_coefficients",
          z3.And((s*i+u)+(t*i+v)==(s+t)*i+(u+v),
                 (s*i+u)-(t*i+v)==(s-t)*i+(u-v),
                 v*(s*i+u)==(v*s)*i+v*u),
          kind="inductive",logic="QF_NIA",som=True,
          detail="Affine propagation uses only ring identities, also valid modulo the MIR word size.")
    word, slope, intercept, factor = z3.BitVecs("z_word z_slope z_intercept z_factor",64)
    valid("Fhs.MirAlgebra","zip_wrapping",
          factor*(slope*word+intercept)==(factor*slope)*word+factor*intercept,som=True,
          detail="Hoisted invariant scaling preserves wrapping i64 address computation.")
    valid("Fhs.MirAlgebra","zip_endpoints",
          z3.Implies(z3.And(lo>=0,lo<=i,i<hi,hi<2**31,-2**31<=s,s<2**31,-2**60<off,off<2**60,
                            0<=s*lo+off,s*lo+off<n,0<=s*(hi-1)+off,s*(hi-1)+off<n,n<2**60),
                     z3.And(-2**63<s*i,s*i<2**63,0<=s*i+off,s*i+off<n,8*(s*i+off)<2**63)),
          logic="QF_NIA",som=True,detail="Signed endpoint bounds cover the complete row and bound every intermediate.")
    valid("Fhs.MirAlgebra","zip_gcd",
          z3.Implies(z3.And(s==p*d,t==q*d,u+s*i==v+t*j),u-v==d*(q*j-p*i)),
          logic="QF_NIA",kind="inductive",som=True,
          detail="A collision requires divisibility of the displacement by each common divisor.")
    valid("Fhs.MirAlgebra","zip_euclid",
          z3.Implies(z3.And(d>0,s==p*d,t==q*d),s-t*i==(p-q*i)*d),
          logic="QF_NIA",kind="inductive",som=True,
          detail="A Euclidean remainder step preserves divisibility, also backwards by adding the multiple.")
    valid("Fhs.MirAlgebra","zip_displacement",
          z3.Implies(z3.And(t!=0,j>=0,u+s*i==v+t*j),z3.Abs(u+s*i-v)==z3.Abs(t)*j),
          logic="QF_NIA",kind="inductive",som=True,
          detail="At a collision the absolute distance is the destination lane times its pitch.")
    valid("Fhs.MirAlgebra","zip_finite",
          z3.Implies(z3.And(p>0,d==p*j), (d==p*i)==(i==j)),
          logic="QF_NIA",kind="inductive",
          detail="The exact membership check only admits a colliding store at the same lane.")
    k,b,h,m,r,first = z3.Ints("z_k z_b z_h z_m z_r z_first")
    # x = s*u + t*p, y = s*v + t*q. Reducing the next coefficient
    # modulo t adds h*t. At the last step x is the common divisor.
    valid("Fhs.MirAlgebra","zip_bezout",
          (s*u+t*p)-k*(s*v+t*q)==s*(u-k*v+h*t)+t*(p-k*q-s*h),
          logic="QF_NIA",kind="inductive",som=True,
          detail="The Euclidean step preserves the coefficient of the read stride modulo the write pitch.")
    valid("Fhs.MirAlgebra","zip_inverse",
          z3.Implies(z3.And(d>0,d==u*(d*k)-b*(d*m)),1==u*k-b*m),
          logic="QF_NIA",kind="inductive",som=True,
          detail="Dividing both strides by their positive gcd gives a modular inverse of the reduced stride.")
    # At a collision k*i = r + (q+j)*m. Conversely any lane
    # u*r-h*m gives a write coordinate b*r-k*h-q before clipping.
    valid("Fhs.MirAlgebra","zip_solution",
          z3.Implies(z3.And(1==u*k-b*m,k*i==r+(q+j)*m),
                     i-u*r==m*(u*(q+j)-b*i)),
          logic="QF_NIA",kind="inductive",som=True,
          detail="Every collision belongs to the selected residue class of read lanes.")
    valid("Fhs.MirAlgebra","zip_converse",
          z3.Implies(1==u*k-b*m,k*(u*r-h*m)-(r+q*m)==m*(b*r-k*h-q)),
          logic="QF_NIA",kind="inductive",som=True,
          detail="Every selected read lane is on the infinite write progression.")
    valid("Fhs.MirAlgebra","zip_clip",
          z3.Implies(z3.And(m>0,lo<=first,first<lo+m,i>=lo,i<=hi,i-first==m*k),
                     z3.And(first<=hi,z3.Or(i==first,first+m<=hi))),
          logic="QF_NIA",kind="inductive",
          detail="After clipping, a second possible collision must be at least one period later.")
    # lo = q*m+b, delta = (r+m-b) mod m. Thus the first
    # candidate is in [lo,lo+m) and congruent to r.
    valid("Fhs.MirAlgebra","zip_first",
          z3.Implies(z3.And(m>0,lo==q*m+b,0<=b,b<m,0<=r,r<m,
                            d==r+m-b-h*m,0<=d,d<m,first==lo+d),
                     z3.And(lo<=first,first<lo+m,first-r==(q+1-h)*m)),
          logic="QF_NIA",kind="inductive",som=True,
          detail="Shifting a residue to the lower bound yields the first candidate in the span.")
    valid("Fhs.MirAlgebra","zip_span_clip",
          z3.Implies(z3.And(s>0,(lo-1)*s<u,u<=lo*s,hi*s<=v,v<(hi+1)*s),
                     z3.And(u<=i*s,i*s<=v)==z3.And(lo<=i,i<=hi)),
          logic="QF_NIA",kind="inductive",som=True,
          detail="Ceiling and floor of the clipped physical span give exactly the ascending read lanes.")
    valid("Fhs.MirAlgebra","zip_intersection",
          z3.Implies(z3.And(s!=t,u+s*i==v+t*i,u+s*j==v+t*j),i==j),
          logic="QF_NIA",kind="inductive",som=True,
          detail="Distinct slopes agree on at most one logical lane, regardless of direction.")
    valid("Fhs.MirAlgebra","zip_mod_bounds",
          z3.Implies(z3.And(1<=m,m<=2**31,0<=q,q<=2**31,0<=v,v<=2**31,0<=u,u<=2**31,
                            0<=r,r<m,0<=lo,lo<2**31,0<=p,p<m),
                     z3.And(q*v<2**63,u*m<2**63,lo+r+m<2**63,0<=u+m-p,u+m-p<2**63)),
          logic="QF_NIA",detail="Multiplication and reduced coefficient subtraction fit even for INT32_MIN strides.")
    valid("Fhs.MirAlgebra","zip_reverse",
          z3.Implies(z3.And(lo<=i,i<hi),
                     z3.And(0<=hi-1-i,hi-1-i<hi-lo,off-i==off-(hi-1)+(hi-1-i))),
          logic="QF_LIA",kind="inductive",detail="Three descending unit strides share a reversed contiguous coordinate.")
    valid("Fhs.MirAlgebra","zip_opposite",
          z3.Implies(z3.And(0<=lo,lo<=i,i<hi,n==hi-lo),
                     z3.And(0<=i-lo,i-lo<n,0<=hi-1-i,hi-1-i<n,
                            off-(hi-1)+n-1-(i-lo)==off-i,
                            off+lo+n-1-(hi-1-i)==off+i)),
          logic="QF_LIA",kind="inductive",
          detail="Both choices of the decreasing operand visit the reversed physical source at each destination.")
    valid("Fhs.MirAlgebra","zip_reverse_group",
          z3.Implies(z3.And(0<=i,i+4<=n,0<=j,j<4),
                     z3.And(0<=n-i-4,n-i-4+(3-j)==n-1-(i+j),n-1-(i+j)<n)),
          logic="QF_LIA",kind="inductive",detail="Four reversed lanes end exactly where the remaining prefix starts.")
    lanes = z3.BitVecs("zr_r0 zr_r1 zr_r2 zr_r3",64)
    permuted = z3.Concat(*lanes)
    valid("Fhs.LLVM","zip_reverse_lanes",
          z3.And(*(z3.Extract(64*j+63,64*j,permuted)==lanes[3-j] for j in range(4))),
          detail="Lane selector 3,2,1,0 reverses the original little-endian i64 vector.")
    valid("Fhs.MirAlgebra","zip_cost",
          z3.Implies(z3.And(n>=0,n<2**60,1<=width,width<=8,0<=p,p<=3,2<=q,q<=4),
                     z3.And(n/4*q<2**64,8+p*((n/4+width-1)/width)<2**64)),
          logic="QF_NIA",detail="Line-split score and lane savings fit without overflowing the dispatch counters.")
    valid("Fhs.MirAlgebra", "zip_extent",
          z3.Implies(z3.And(0 <= lo, lo <= i, i < hi, hi <= n, n <= (2**63-1)//8,
                            0 <= off, off <= n-hi),
                     z3.And(0 <= off+lo, off+lo <= off+i, off+i < n, 8*(off+i+1) < 2**63,
                            i+1 <= hi, 0 < 8*(hi-lo), 8*(hi-lo) < 2**63)),
          logic="QF_LIA", detail="Each independent span check justifies pointer arithmetic and the final increment.")
    a, b = z3.BitVecs("z_src z_dst", 64)
    distance = z3.If(z3.ULT(a,b), b-a, a-b)
    length = z3.BitVec("z_bytes", 64)
    valid("Fhs.MirAlgebra", "zip_distance",
          z3.Implies(z3.And(z3.UGE(a+length,a), z3.UGE(b+length,b)),
                     (z3.Or(a == b, z3.UGE(distance,length))) ==
                     z3.Or(a == b, z3.ULE(a+length,b), z3.ULE(b+length,a))),
          detail="Unsigned distance accepts exactly equal or disjoint non-wrapping intervals.")
    x, y, z = z3.Ints("z_left z_right z_out")
    def compatible(t):
        return z3.Or(t == z, t+n <= z, z+n <= t)
    valid("Fhs.MirAlgebra", "zip_independent",
          z3.Implies(z3.And(compatible(x), compatible(y), 0 <= i, i < n, 0 <= j, j < n, i != j),
                     z3.And(z+i != x+j, z+i != y+j, z+i != z+j)),
          kind="inductive", logic="QF_LIA",
          detail="Neither input can read an earlier lane's store. The two inputs may overlap arbitrarily.")
    ledger.prove_sat("Fhs.MirAlgebra", "zip_shifted_mutant",
                     z3.And(compatible(x), 0 <= i, i < j, j < n, z+i == y+j), logic="QF_LIA",
                     detail="Omitting the second input check admits a carried dependence.")
    valid("Fhs.MirAlgebra", "zip_partition",
          z3.Implies(z3.And(0 <= i, i < n, width == n/4*4),
                     z3.And(width <= n, n-width < 4, i == i/4*4+i%4, 0 <= i%4, i%4 < 4,
                            (i < width) == (i/4 < n/4))),
          kind="inductive", logic="QF_LIA", detail="Four-lane groups and the scalar tail cover each index once.")
    valid("Fhs.MirAlgebra", "zip_ragged",
          z3.Implies(z3.And(i >= 1, 0 <= j, j < i, i < n),
                     z3.And(i*(i-1)+2*j < n*(n-1),
                            z3.If(j+1 < i,i*(i-1)+2*(j+1), (i+1)*i) == i*(i-1)+2*j+2)),
          kind="inductive", logic="QF_NIA", som=True,
          detail="Each triangular row is versioned separately. No disjointness is assumed between rows.")
    left = [z3.BitVec(f"z_a_{k}",64) for k in range(4)]
    right = [z3.BitVec(f"z_b_{k}",64) for k in range(4)]
    def lane(v,k):
        return z3.Extract(64*k+63,64*k,v)
    for op in range(7):
        xs, ys = z3.Concat(*left[::-1]), z3.Concat(*right[::-1])
        vec = z3.Concat(*(operation(op,lane(xs,k),lane(ys,k)) for k in reversed(range(4))))
        valid("Fhs.LLVM", f"zip_lane_{op}",
              z3.And(*(lane(vec,k) == operation(op,left[k],right[k]) for k in range(4))),
              detail="Lane-wise unsigned 64-bit arithmetic preserves extraction order and wrapping.")
    span = z3.BitVec("z_span",64)
    valid("Fhs.LLVM", "zip_span",
          z3.Implies(z3.And(span >= -(2**62), span < 2**62),
                     z3.And(((span << 1) >> 1) == span, (((span << 1) | 1) >> 1) == span)),
          detail="Arithmetic shift preserves direction for either view tag.")


def zip_kernel(ir, fast, affine=False):
    """Compare actual calls and returned storage to ordered scalar semantics.
    The C helper is modeled by a simultaneous update only on successful dispatch.
    """
    module = parse_module(ir)

    def bv(n):
        return z3.BitVecVal(n,64)

    def integer(n):
        return z3.simplify(n).as_signed_long()

    def ptr(i):
        return ("ptr",-1,(i,))

    def run(name, dims, starts, count=6, reverse=False, trap=False, successes=1):
        cells = tuple(z3.BitVec(f"zip_{name}_{k}",64) for k in range(max(starts)+count))
        views = [(ptr(k), bv(2*count+1)) for k in starts]
        if reverse:
            views[0] = ptr(starts[0]+count-1), bv(1-2*count)
        calls, events, checks = [], [], []

        def access(args, mem, path):
            (head, span), index, stride = args
            require(stride == ("sizeof","i64"), "incorrect zip element stride")
            pos = integer(index)
            n = integer(span) >> 1
            valid = 0 <= pos < abs(n)
            if z3.is_true(z3.simplify(path)):
                events.append((head[2][0], pos, valid))
            return z3.BoolVal(valid), ptr(head[2][0]+(pos if n > 0 else -pos) if valid else 0), mem

        def kernel(args, mem, path):
            a, an, b, bn, c, cn, low, high, base, kind = args
            x, y, z = [p[2][0] for p in (a,b,c)]
            lo, hi, off, op = map(integer,(low,high,base,kind))
            bounds = [integer(v) for v in (an,bn,cn)]
            valid = (0 <= lo < hi and off >= 0 and 0 <= op <= 6
                     and all(hi+off <= n <= (2**63-1)//8 for n in bounds)
                     and all(t == z or abs(t-z) >= hi-lo for t in (x,y)))
            if z3.is_true(z3.simplify(path)):
                calls.append(valid)
                checks.append(z3.BoolVal(bounds == [(-count if reverse and t == starts[0]+count-1 else count)
                                                    for t in (x,y,z)]))
            if valid:
                before = mem[-1]
                after = list(before)
                for k in range(lo+off,hi+off):
                    after[z+k] = operation(op,before[x+k],before[y+k])
                mem = {**mem, -1:tuple(after)}
            return z3.BoolVal(True), bv(int(valid)), mem

        def independent(left, right, size):
            first, last, step = left
            start, end, stride = right
            return ((first,step) == (start,stride) or max(first,last) < min(start,end)
                    or min(first,last) > max(start,end) or (first-start) % gcd(step,stride) != 0
                    or all(first+step*i != start+stride*j
                           for i in range(size) for j in range(size) if i != j))

        def dispatch(args, mem, path):
            a, an, b, bn, c, cn, *tail = args
            lo, hi, sx, ox, sy, oy, sz, oz, op = map(integer,tail)
            src = [p[2][0] for p in (a,b,c)]
            lengths = list(map(integer,(an,bn,cn)))
            seq = [(s*lo+o,s*(hi-1)+o,s) for s,o in ((sx,ox),(sy,oy),(sz,oz))]
            ranges = [(head+u,head+v,s) for head,(u,v,s) in zip(src,seq)]
            valid = (0 <= lo < hi < 2**31 and 0 <= op <= 6 and sz != 0
                     and all(abs(o) < 2**60 for o in (ox,oy,oz))
                     and all(0 <= min(u,v) <= max(u,v) < n < 2**60 and -2**31 <= s < 2**31
                             for (u,v,s),n in zip(seq,lengths))
                     and all(independent(r,ranges[-1],hi-lo) for r in ranges[:2]))
            if z3.is_true(z3.simplify(path)):
                calls.append(valid)
                checks.append(z3.BoolVal(lengths == [count]*3))
            if valid:
                before = mem[-1]
                after = list(before)
                for i in range(hi-lo):
                    x, y, z = [head+s*i for head,_,s in ranges]
                    after[z] = operation(op,before[x],before[y])
                mem = {**mem, -1:tuple(after)}
            return z3.BoolVal(True), bv(int(valid)), mem

        ex = SymbolicExecutor(module,max_loop_iters=18,
                              external_models={"fh_packed_at":access, "fast_rt_try_zip_int":kernel,
                                               "fast_rt_try_affine_int":dispatch})
        ok, result, cut, mem = ex.call(ex.find_function("Main_"+name), [*map(bv,dims),*views], mem={-1:cells})
        attempts = dims[1] if name == "triangle" else (dims[0]*(dims[0]+1)//2 if name == "wedge" else 1)
        checks.extend([z3.Not(cut), z3.Not(ok) if trap else ok,
                       z3.BoolVal(sum(calls) == (successes if fast else 0)),
                       z3.BoolVal(len(calls) == (attempts if fast else 0))])
        if trap:
            checks.append(z3.BoolVal(bool(events) and events[-1][1:] == (count,False)))
            return z3.And(*checks)
        expected = list(cells)
        if name == "blend":
            lo,hi,sx,ox,sy,oy,sz,oz = dims
            for i in range(lo,hi):
                expected[starts[2]+sz*i+oz] = expected[starts[1]+sy*i+oy] - expected[starts[0]+sx*i+ox]
            indexes = []
        elif name == "wedge":
            n = dims[0]
            for p in range(n):
                for r in range(p+1):
                    for i in range(r):
                        base = p*n+r
                        expected[starts[1]+base+i] = expected[starts[0]+base+r-i]
            indexes = []
        elif name == "triangle":
            indexes = [r*dims[0]+j for r in range(dims[1]) for j in range(r)]
        elif name in ("prefix","copy"):
            indexes = range(int(name == "prefix"),dims[0])
        else:
            indexes = range(*dims)
        for i in indexes:
            p = starts[-1]+i
            src = starts[0]+(count-1-i if reverse else i)-(name == "prefix")
            a = expected[src]
            if name == "copy":
                expected[p] = a
            elif name == "triangle":
                expected[p] -= a
            elif name == "combine":
                expected[p] = a*expected[starts[1]+i]
            else:
                expected[p] += a
        checks.extend([ex._ptr_eq(result[0],views[-1][0]), result[1] == views[-1][1]])
        checks.extend(a == b for a,b in zip(mem[-1],expected))
        return z3.And(*checks)

    if affine:
        return {
            "blend": z3.And(run("blend",(1,5,2,0,-1,5,2,1),(0,12,24),count=12),
                            run("blend",(0,4,2,0,0,4,2,1),(0,8,0),count=8),
                            run("blend",(0,4,1,0,1,1,1,2),(0,6,12)),
                            run("blend",(0,4,-1,4,-1,5,-1,4),(0,6,0)),
                            run("blend",(0,4,1,0,1,0,1,1),(0,6,0),successes=0),
                            run("blend",(0,4,1,0,1,0,1,1),(6,0,0),successes=0),
                            run("blend",(0,4,1,0,1,0,0,2),(0,6,12),successes=0),
                            run("blend",(0,4,1,0,2,0,1,0),(0,6,12),trap=True,successes=0)),
            "wedge": z3.And(run("wedge",(3,),(0,12),count=12,successes=3),
                            run("wedge",(3,),(0,0),count=12,successes=3),
                            run("wedge",(4,),(0,0),count=20,successes=5)),
        }
    return {
        "plus": z3.And(run("plus",(1,6),(0,6)),run("plus",(0,6),(0,0)),
                       run("plus",(0,6),(0,1),successes=0),run("plus",(0,6),(0,6),reverse=True,successes=0),
                       run("plus",(0,7),(0,6),trap=True,successes=0),run("plus",(5,2),(0,6),successes=0)),
        "combine": z3.And(run("combine",(1,6),(0,1,7)),run("combine",(0,6),(0,7,0)),
                          run("combine",(0,6),(0,7,8),successes=0),run("combine",(1,6),(1,7,0),successes=0)),
        "triangle": z3.And(run("triangle",(3,3),(0,9),count=9,successes=2),
                           run("triangle",(1,4),(0,1),count=7,successes=1)),
        "copy": z3.And(run("copy",(6,),(0,6)),run("copy",(6,),(0,1),successes=0)),
        "prefix": run("prefix",(6,),(0,0),successes=0),
    }


def translations(ledger, auditor):
    laws(ledger)
    for fixture, affine in (("zip",False),("affine_views",True)):
        validate(ledger, auditor, fixture, affine)


def validate(ledger, auditor, fixture, affine):
    source = (ROOT / f"tests/ok/dependent_{fixture}.hs").read_text()
    for mode in ("none","affine","all","default"):
        flags = ("-O2",) if mode == "default" else ("-O0","--mir-passes="+mode)
        ir, _ = compile_ir(source,name="Main",flags=flags)
        auditor.record_ir("ZipTV_"+fixture+"_"+mode, ir, verify_ir_safety(ir, require_main=True))
        claims = zip_kernel(ir,mode != "none",affine)
        if mode == "none":
            baseline = claims
            continue
        for name, claim in claims.items():
            ledger.prove_valid("Fhs.MirAlgebra", f"TV_zip_{name}_{mode}", z3.And(baseline[name],claim),
                               kind="translation_validation",
                               detail="LLVM before and after versioning agrees with ordered shared-memory semantics. "
                                      "Symbolic i64 cells, fixed extents, runtime guard and packed slot models.")
