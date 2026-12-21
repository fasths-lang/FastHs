"""Integer domains, inferred local contracts, growing kinds and Nat offsets."""
from math import comb, prod

import z3

from proof import require


def laws(ledger):
    valid = ledger.prove_valid
    n, m, d, q, r, p, s, a, b = z3.Ints("ai_n ai_m ai_d ai_q ai_r ai_p ai_s ai_a ai_b")
    u, v, w, x, y = z3.Ints("ai_u ai_v ai_w ai_x ai_y")
    # Fraction-free reduction and completion. Here p is the current
    # inequality, q a vanishing equality, and r the monomial multiplier.
    valid("Fhs.Dependent", "ideal_reduce",
          z3.Implies(z3.And(d > 0, q == 0), (d*p-a*r*q >= 0) == (p >= 0)),
          logic="QF_NIA", kind="inductive",
          detail="Positive scaling preserves row orientation, even with a negative coefficient to cancel.")
    valid("Fhs.Dependent", "ideal_pair",
          z3.Implies(z3.And(a*x+u == 0, b*y+v == 0, s*x == r*y),
                     b*s*u-a*r*v == 0),
          logic="QF_NIA", kind="inductive", som=True,
          detail="Cancel the common leading product of two exact rows at their multiset lcm.")
    valid("Fhs.Dependent", "ideal_chain",
          z3.Implies(z3.And(x*y == a,y*w == b,a*w*w <= n),
                     x*b*w <= n),
          logic="QF_NIA", som=True, detail="A non-unit overlap can transport an inequality by two factors.")
    A,B,C,G,H = z3.Bools("ai_A ai_B ai_C ai_G ai_H")
    valid("Fhs.Dependent", "path_cases",
          z3.And(z3.Or(A,B) == z3.Or(A,z3.And(z3.Not(A),B)),
                 z3.Not(z3.And(A,B)) == z3.Or(z3.Not(A),z3.And(A,z3.Not(B))),
                 z3.If(A,B,C) == z3.Or(z3.And(A,B),z3.And(z3.Not(A),C)),
                 (x != y) == z3.Or(x+1 <= y,y+1 <= x),
                 z3.Implies(z3.And(z3.Implies(A,G),z3.Implies(B,G),z3.Or(A,B)),G)),
          logic="QF_LIA", kind="inductive", detail="Polarity, strict disequality and universal discharge on a union.")
    valid("Fhs.Dependent", "contract_cycle",
          z3.Implies(z3.And(G == z3.And(C,H), H == z3.And(A,B)), G == z3.And(A,B,C)),
          kind="inductive", detail="Pull callee obligations back through an input permutation and conjoin the local leaf.")
    valid("Fhs.Dependent", "contract_permutation",
          z3.Implies(z3.And(x>0,y>0,q>0),z3.And(y>0,q>0,x>0)),
          logic="QF_LIA", kind="inductive", detail="The inferred three-slot invariant is closed under a full turn.")
    # Lexical beta reduction must override the defining environment
    # only at the binder. The dynamic caller's environment is irrelevant.
    saved = z3.Array("ai_saved",z3.IntSort(),z3.IntSort())
    valid("Fhs.Static", "lambda_environment",
          z3.Select(z3.Store(saved,x,n),y) == z3.If(x==y,n,z3.Select(saved,y)),
          logic="QF_AUFLIA", kind="inductive", detail="Lookup at a fresh binder preserves all other captures.")
    valid("Fhs.Parser", "lambda_order",
          z3.Implies(x != y, z3.And(z3.Select(z3.Store(z3.Store(saved,x,n),y,m),x) == n,
                                     z3.Select(z3.Store(z3.Store(saved,x,n),y,m),y) == m)),
          logic="QF_AUFLIA", kind="inductive", detail="Distinct successive curried binders retain their own actuals.")
    valid("Fhs.Rename", "lambda_alpha",
          z3.Implies(z3.And(x != y, x != q),
                     z3.Select(z3.Store(saved,y,n),x)+n == z3.Select(z3.Store(saved,q,n),x)+n),
          logic="QF_AUFLIA", kind="inductive", detail="A fresh display binder cannot change an outer free value.")
    valid("Fhs.Static", "lambda_delayed",
          z3.Implies(z3.And(n>0,m==0),m<n), logic="QF_LIA",
          detail="A deferred recursive edge supplies no argument proving descent and fails saturation.")
    # Any coefficient of the residual polynomial in the counter is a
    # quadratic in the parameters. Verify recovery for generic coefficients.
    def poly(i,j):
        return u+v*i+w*j+p*i*i+q*i*j+r*j*j
    z0 = poly(0,0)
    xx = poly(2,0)-2*poly(1,0)+z0
    yy = poly(0,2)-2*poly(0,1)+z0
    xy = 2*(poly(1,1)-poly(1,0)-poly(0,1)+z0)
    linx,liny = 2*(poly(1,0)-z0)-xx,2*(poly(0,1)-z0)-yy
    valid("Fhs.Static","grid_reconstruct",
          2*poly(x,y) == 2*z0+linx*x+liny*y+xx*x*x+xy*x*y+yy*y*y,
          kind="inductive", logic="QF_NIA", som=True,
          detail="Origin, first and second differences and pairwise crosses recover every quadratic coefficient.")
    valid("Fhs.Static","grid_degree",
          z3.Implies(z3.And(n>=0,m>=0,n+m<=2,n==2),m==0),
          logic="QF_LIA",kind="inductive",detail="A lag of weight two can only multiply a parameter-independent factor.")
    valid("Fhs.Static","grid_exact",
          z3.Implies(z3.And(d>0,p==d*q,a==d*b),p*x+a*y==d*(q*x+b*y)),
          logic="QF_NIA",kind="inductive",som=True,detail="The common exact quotient is preserved by integer combinations.")
    valid("Fhs.Static","exp_sum",
          z3.Implies(p==q*r, a*p==q*(a*r)),logic="QF_NIA",kind="inductive",som=True,
          detail="With base case q*1=q, advancing the second exponent preserves the power product law.")
    valid("Fhs.Static","exp_square",
          z3.Implies(z3.And(x==p,y==p),x*y==p*p),logic="QF_NIA",kind="inductive",
          detail="Splitting a doubled exponent into equal summands gives exactly the repeated squaring step.")
    valid("Fhs.Static","period_window",
          z3.Implies(z3.And(u==x,v==y,d>0),z3.And(v==y,(u*u+v+1)%d==(x*x+y+1)%d)),
          logic="QF_NIA",kind="inductive",detail="Equal whole windows remain equal through an autonomous nonlinear update.")
    for period in range(2,33):
        valid("Fhs.Static",f"period_select_{period}",
              z3.Implies(z3.And(0 <= m,m < period),
                         ((n%period+period-1-m)%period)/(period-1) == z3.If(n%period==m,1,0)),
              logic="QF_LIA",detail="A rotated remainder selects exactly its own residue.")
    # These four small fields admit a finite check over *all* residues
    # and input exponents, including the zero residue with positive powers.
    for prime in (2,3,5,7):
        reduced = [z3.Implies(z3.And(x==base,n==k),
                              z3.IntVal(pow(base,k,prime)) ==
                              z3.IntVal(pow(base,1+(k-1)%(prime-1),prime)))
                   for k in range(1,17) for base in range(prime)]
        valid("Fhs.Dependent",f"field_power_{prime}",z3.And(*reduced),
              logic="QF_LIA",kind="bounded",detail="Enumerate every residue and supported monomial exponent.")
    valid("Fhs.Dependent","field_pivot",
          z3.Implies(z3.And(x==m*n,y==m*p),a*x-b*y == m*(a*n-b*p)),
          logic="QF_NIA",kind="inductive",som=True,
          detail="The division-free pivot of two vanishing rows still vanishes modulo the prime.")
    valid("Fhs.Dependent","field_congruence",
          z3.Implies(z3.And(x==m*n+a,y==m*p+b),x*y-a*b==m*(n*y+p*a)),
          logic="QF_NIA",kind="inductive",som=True,
          detail="Multiplication transports integer congruence to each product of residue columns.")
    valid("Fhs.Static","eventual_start",
          z3.Implies(z3.And(a>=0,b>=0,m>=a,n>=b,a+b>=s),m+n>=s),
          logic="QF_LIA",kind="inductive",
          detail="Adding conservative rank minima cannot move a transient value into the cycle.")
    for period in range(1,33):
        valid("Fhs.Static",f"eventual_rotate_{period}",
              z3.Implies(z3.And(0<=s,s<=n),
                         (n%period + (period-s%period)%period)%period == (n-s)%period),
              logic="QF_LIA",detail="Rotate the cycle to absolute residues only after the entry rank.")
    # Clear denominators by scaling each input by the total weight.
    # For the weighted AM-GM induction take one value on either side
    # of the integer center, replace the pair by its center and residual,
    # then remove one center. This keeps the mean and can only increase
    # the product. Equal exponents give the same product on both sides.
    valid("Fhs.Dependent", "mean_pair",
          z3.Implies(z3.And(0 <= x, x <= m, m <= y, p >= 0, s+x+y == n*m),
                     z3.And(x+y-m >= 0, s+x+y-m == (n-1)*m,
                            p*x*y <= p*m*(x+y-m))),
          logic="QF_NIA", kind="inductive", som=True,
          detail="Balance opposite deviations, keeping the remaining mean and increasing the product.")
    valid("Fhs.Dependent", "mean_exponent",
          z3.Implies(z3.And(a >= 0, n >= 0, u == a*x, v == n*x),
                     z3.And(u+v == (a+n)*x, a*(x+y) == a*x+a*y)),
          logic="QF_NIA", kind="inductive", som=True,
          detail="Count repeated factors by addition of multiplicities without expanding weights.")
    valid("Fhs.Dependent", "mean_domination",
          z3.Implies(z3.And(s < 0, 0 <= b, b <= n, w >= 0, p >= n*w), s+b*w-p < 0),
          logic="QF_NIA", detail="Smaller coefficients cannot overcome the strict constant deficit.")
    valid("Fhs.Dependent", "root_cap",
          z3.Implies(z3.And(x >= 0, n >= 0, p >= 0),
                     z3.If(p*x <= n,p*x,n+1) ==
                     z3.If(z3.If(p <= n,p,n+1)*x <= n,z3.If(p <= n,p,n+1)*x,n+1)),
          logic="QF_NIA", kind="inductive",
          detail="Saturation at cap+1 preserves the comparison after another multiplication, including zero.")
    valid("Fhs.Dependent", "root_inverse",
          z3.Implies(z3.And(n >= 0, a > 0, p >= 0, q >= 0, r >= 0, r < a, n == q*a+r),
                     z3.And((p*a <= n) == (p <= q), (p*a >= n+1) == (p > q))),
          logic="QF_NIA", detail="Floor the upper bound and use the predecessor of a strict lower threshold.")
    valid("Fhs.Dependent", "root_search",
          z3.Implies(z3.And(0 <= a, a+1 < b, a <= x, x < b, m == (a+b)/2, p <= q, q <= r),
                     z3.And(a < m, m < b, z3.Implies(q <= n,p <= n), z3.Implies(n < q,n < r))),
          logic="QF_LIA", kind="inductive",
          detail="Bisection strictly shrinks a bracket and never discards a boundary of a monotone power.")
    valid("Fhs.Dependent", "zero_factor",
          z3.Implies(z3.And(x >= 0, y >= 0, u >= 0, a > 0, -a*x*y-u >= 0),
                     z3.Or(x == 0,y == 0)),
          kind="inductive", logic="QF_NIA",
          detail="Every factorization of a forced zero has a zero factor, including repeated factors.")
    branch = z3.Bool("ai_branch")
    valid("Fhs.Dependent", "recursive_join",
          z3.Implies(z3.And(p >= 0,q >= 0,u-v >= 0,v-u >= 0),
                     z3.And(z3.If(branch,p,q) >= 0,z3.If(branch,u,v) == u,
                            z3.If(branch,v,u) == u)),
          kind="inductive", logic="QF_LIA",
          detail="Conjoin input-only premises and require equal indexed results before rechecking each return.")
    # An arbitrary candidate at each rotation must imply the leaf and
    # the next candidate. The conjunction is the weakest such solution.
    ca,cb,cc = z3.Bools("ai_rot0 ai_rot1 ai_rot2")
    def closed(a,b,c):
        return z3.And(z3.Implies(a,z3.And(r > 0,b)), z3.Implies(b,z3.And(p > 0,c)),
                      z3.Implies(c,z3.And(q > 0,a)))
    required = z3.And(p > 0,q > 0,r > 0)
    valid("Fhs.Dependent", "recursive_rotation",
          z3.And(closed(required,required,required),
                 z3.Implies(z3.And(closed(ca,cb,cc),ca),required)),
          kind="inductive", logic="QF_LIA",
          detail="Close the three-slot obligation under rotation before exposing it to a caller.")
    ledger.prove_sat("Fhs.Dependent", "recursive_join_mutant",
                     z3.And(p >= 0,q < 0,z3.If(branch,p,q) < 0),
                     logic="QF_LIA", detail="Taking only the first return can miss the alternative's premise.")

    # First-order code pointers plus evaluated prefixes. Structural
    # arrow kinds must be injective even when arities happen to agree.
    kind = z3.Datatype("AiKind")
    kind.declare("base",("tag",z3.IntSort()))
    kind.declare("arrow",("domain",kind),("result",kind))
    kind = kind.create()
    k1,k2,k3,k4 = z3.Consts("ak1 ak2 ak3 ak4",kind)
    valid("Fhs.Syntax", "static_arrow",
          z3.And((kind.arrow(k1,k2) == kind.arrow(k3,k4)) == z3.And(k1 == k3,k2 == k4),
                 kind.arrow(k1,k2) != kind.base(n)),
          kind="inductive", logic=None, detail="Arrow slots preserve domain and codomain independently.")
    valid("Fhs.Static", "closure_saturation",
          z3.Implies(z3.And(0 <= u, u < n, v >= 0, a == u+v),
                     z3.And((a < n) == (v < n-u), a-n == v-(n-u),
                            z3.Implies(a >= n,z3.And(a-n >= 0,a-n < v)))),
          kind="inductive", logic="QF_LIA",
          detail="A named closure consumes its missing prefix and passes only surplus arguments to the result.")
    valid("Fhs.Static", "closure_descent",
          z3.Implies(z3.And(0 <= m, m <= n, 0 <= q, q <= p, z3.Or(m < n,q < p)),
                     z3.And(m+q < n+p,m+q >= 0)),
          kind="inductive", logic="QF_LIA",
          detail="Partial captures must leave the current recursive component. Saturated cycles still decrease.")
    valid("Fhs.Static", "certificate_product",
          z3.Implies(z3.And(a > 0,b > 0,x == p*a,y == q*b),
                     z3.And(x*b+y*a == (p+q)*a*b, x*y == (p*q)*a*b)),
          kind="inductive", logic="QF_NIA", som=True,
          detail="Addition and multiplication of scaled integer polynomials implement pointwise evaluation.")
    valid("Fhs.Static", "certificate_horner",
          z3.And((x+a)*(p+q)+b == x*p+x*q+a*p+a*q+b,
                 x*(p+q) == x*p+x*q, x*(p*q) == (x*p)*q),
          kind="inductive", logic="QF_NIA", som=True,
          detail="Substitution of a shifted counter distributes over coefficient sums and convolution.")
    valid("Fhs.Static", "certificate_quotient",
          z3.Implies(z3.And(a > 0, b > 0, u >= 0, p == u*a, p*b == x*a, x == q*b+r, r >= 0,r < b),
                     z3.And(u == q, r == 0)),
          logic="QF_NIA", detail="An integer-valued candidate and exact cross product certify natural division.")
    def falling(x,d):
        return prod(x-i for i in range(d))
    valid("Fhs.Static", "certificate_binomial",
          z3.And(*[z3.And(falling(n+1,i)-falling(n,i) == i*falling(n,i-1),
                          z3.BoolVal(falling(0,i) == 0 and 720 % prod(range(1,i+1)) == 0))
                   for i in range(1,7)]),
          kind="inductive", logic="QF_NIA", som=True,
          detail="Pascal's recurrence from zero makes each falling factorial divided by i! integer-valued.")
    valid("Fhs.Static", "certificate_nonlinear",
          z3.And((n+1)*(n+1)+(n+1) == (n+1)*(n+2),
                 n*n+(n+1)*(n+1)+6*n+7 == 2*(n+2)*(n+2),
                 (n*n+n)+(n+1)*(n+2)+2*(3*n+5) == 2*(n+2)*(n+3)),
          kind="inductive", logic="QF_NIA", som=True,
          detail="Validate the nonlinear and two-predecessor examples for every counter after clearing denominators.")
    valid("Fhs.Dependent", "quadratic_projection",
          4*a*(-a*x*x+b*x+p)+(2*a*x-b)*(2*a*x-b) == b*b+4*a*p,
          kind="inductive", logic="QF_NIA", som=True,
          detail="Complete one square with arbitrary polynomial coefficients and constant part.")
    gap = z3.If(r <= d-r, r, d-r)
    valid("Fhs.Dependent", "quadratic_lattice",
          z3.Implies(z3.And(d > 0, 0 <= r, r < d, y == d*q-r),
                     z3.And(gap >= 0, z3.Or(y >= gap, -y >= gap))),
          logic="QF_NIA", detail="The pivot square has distance at least min(r,g-r) from zero, for signed q.")
    valid("Fhs.Dependent", "quadratic_necessary",
          z3.Implies(z3.And(a > 0, w >= 0, d >= 0, z3.Or(y >= d, -y >= d)),
                     4*a*w+y*y-d*d >= 0),
          logic="QF_NIA", detail="Subtract only the guaranteed square from the projected nonnegative row.")
    valid("Fhs.Dependent", "box_projection",
          z3.Implies(z3.And(x >= 0, x*p+s >= 0, p <= u, s <= v, d > 0, 0 <= r, r < d, v == q*d+r),
                     z3.And(z3.Implies(u == d, x >= -q), z3.Implies(u == -d, x <= q))),
          kind="inductive", logic="QF_NIA",
          detail="A Horner upper bound imposes necessary integer endpoints, even with a signed intercept.")
    # D_j(x) = (x+1)^j - x^j. D_{j+1}(x) = x*D_j(x)+(x+1)^j.
    valid("Fhs.Dependent", "power_difference_step",
          z3.Implies(z3.And(0 <= x, x <= y, 1 <= p, p <= q, 1 <= u, u <= v),
                     z3.And(x*p+u >= x+1, x*p+u <= y*q+v, (x+1)*u <= (y+1)*v,
                            (x+1)*u-x*(u-p) == x*p+u)),
          kind="inductive", logic="QF_NIA",
          detail="Both forward differences and positive shifted powers are nondecreasing from degree one.")
    valid("Fhs.Dependent", "power_peak_search",
          z3.Implies(z3.And(a >= 1, b >= 1, p <= q, q <= r),
                     z3.And(z3.Implies(q*a < b, b-a*p > 0),
                            z3.Implies(q*a >= b, b-a*r <= 0),
                            z3.Implies(r > b, b-a*r < 0))),
          kind="inductive", logic="QF_NIA",
          detail="The sign at a midpoint discards only a monotone half. A maximum lies at or before b.")
    valid("Fhs.Dependent", "inferred_call_obligations",
          z3.Implies(z3.And(0 <= n, 0 <= m, a == n, b == m, p == a, q == b+b),
                     z3.And(z3.And(a > 0, a <= b) == z3.And(n > 0, n <= m),
                            z3.Implies(z3.And(a > 0, a <= b), z3.And(p > 0, p <= q, p == n)),
                            z3.Implies(a > 0, z3.Not(p <= 0)))),
          kind="inductive", logic="QF_LIA",
          detail="Transport both premises to the recursive call with doubled storage. An empty second input fails.")
    valid("Fhs.Static", "window_shift",
          z3.Implies(z3.And(d >= 1, r >= 0, r < d, n >= x+d),
                     z3.And(z3.If(r+1 < d, x+(r+1), x+d) == (x+1)+r, n-(x+1) < n-x)),
          kind="inductive", logic="QF_LIA",
          detail="Every new lag is the next old lag or the new value. The distance to the goal strictly decreases.")
    state = z3.Function("ai_state", z3.IntSort(), z3.IntSort(), z3.IntSort())
    valid("Fhs.Static", "window_congruence",
          z3.Implies(z3.And(a == b, n == m, u == state(n,a), v == state(n+1,a)),
                     z3.And(u == state(m,b), v == state(m+1,b))),
          kind="inductive", logic="QF_UFLIA",
          detail="The symbolic basis uses only congruence including invariant arguments, never injectivity.")
    valid("Fhs.Static", "window_offset",
          z3.Implies(z3.And(p == u+v, q == v+p, w == p+q), w == 2*u+3*v),
          kind="inductive", logic="QF_LIA",
          detail="Three two-predecessor updates starting at arbitrary n compute F(n+4).")
    valid("Fhs.Static", "window_nonlinear",
          z3.Implies(z3.And(p == x, q == y, n == m, a == b),
                     ((n+1)*q+p*p+a) % 1009 == ((m+1)*y+x*x+b) % 1009),
          kind="inductive", logic="QF_NIA",
          detail="Shared predecessor reads preserve a variable coefficient, repeated product and final modulus.")
    valid("Fhs.Dependent", "interval_horner",
          z3.Implies(z3.And(0 <= a, a <= x, x <= b, p <= u, q <= v),
                     x*p+q <= z3.If(u <= 0, a, b)*u+v),
          kind="inductive", logic="QF_NIA",
          detail="At x*p+q multiply the child upper bound by the endpoint selected by its sign.")
    mid = (a+b)/2
    valid("Fhs.Dependent", "interval_partition",
          z3.Implies(z3.And(0 <= a, a < b),
                     z3.And(a <= mid, mid < b,
                            z3.And(a <= x, x <= b) ==
                            z3.Xor(z3.And(a <= x, x <= mid), z3.And(mid < x, x <= b)))),
          logic="QF_LIA", detail="The two subboxes cover the whole interval and have smaller integer widths.")
    valid("Fhs.Dependent", "interval_root_cap",
          z3.Implies(z3.And(x > s, s >= 0, 1 <= p, 0 <= q, q <= p, a >= 0, u <= s*p),
                     z3.And(q*x <= p*x, u+a*q <= (s+a)*p, u-p*x < 0)),
          kind="inductive", logic="QF_NIA",
          detail="For p=x^(d-1), lower powers are bounded by p. Their positive mass s cannot offset -x^d above s.")
    valid("Fhs.Dependent", "integer_peak_identity",
          (2*a*q+r)*(q+x)-a*(q+x)*(q+x) == (2*a*q+r)*q-a*q*q+x*(r-a*x),
          kind="inductive", logic="QF_NIA", som=True,
          detail="Translate b*w-a*w^2 at q=floor(b/(2*a)), with w=q+x.")
    valid("Fhs.Dependent", "integer_peak_neighbors",
          z3.Implies(z3.And(a > 0, 0 <= r, r < 2*a),
                     x*(r-a*x) <= z3.If(r > a, r-a, 0)),
          logic="QF_NIA", detail="An integer monomial can do no better than the two neighbors of the vertex.")
    valid("Fhs.Dependent", "recursive_product_projection",
          z3.Implies(z3.And(p == n, q == m, x == q, y == p+p, u == d+d),
                     z3.And(x == m, y == 2*n, z3.Implies(n != m, y != 2*m))),
          kind="inductive", logic="QF_LIA",
          detail="A complete product pattern retains field positions even as a separate argument doubles on recursion.")
    cap = lambda t: z3.If(t < m, t, m)
    valid("Fhs.Static", "companion_saturation",
          z3.Implies(z3.And(a >= 0, b >= 0, m > 0),
                     z3.And(cap(a+b) == cap(cap(a)+cap(b)),
                            cap(a*b) == cap(cap(a)*cap(b)), cap(0*a) == 0,
                            (cap(a) < m) == (a < m))),
          kind="inductive", logic="QF_NIA",
          detail="Capping nonnegative matrix weights preserves every representable output, including zero times overflow.")
    valid("Fhs.Static", "companion_last_base",
          z3.Implies(z3.And(n >= d, d > 0), z3.And(n-(d-1) > 0, (d-1)+(n-(d-1)) == n)),
          logic="QF_LIA", detail="Project the last base coordinate after n-d+1 shift steps.")
    valid("Fhs.Static", "companion_step",
          z3.Implies(z3.And(u == y, v == z3.Sum(a*x, b*y, p), w == p),
                     n*u+m*v+r*w == (m*a)*x+(n+m*b)*y+(r+m)*p),
          kind="inductive", logic="QF_NIA",
          detail="A shift, weighted predecessor row and invariant parameter agree with left multiplication by a row.")
    valid("Fhs.Static", "companion_square",
          z3.And((u+a*x)*b == u*b+a*(x*b), (a*b)*p == a*(b*p),
                 z3.Implies(z3.And(q >= 0, z3.Or(r == 0, r == 1), n == 2*q+r),
                            s+d*n == (s+d*r)+(2*d)*q)),
          kind="inductive", logic="QF_NIA", som=True,
          detail="Dot products distribute term by term. Consuming the low bit and squaring preserves the remaining exponent.")
    def power(k, i):
        return prod([k]*i)
    valid("Fhs.Static", "companion_forcing",
          z3.And(*[power(n+1,i) == sum(comb(i,j)*power(n,j) for j in range(i+1))
                   for i in range(9)]),
          kind="inductive", logic="QF_NIA", som=True,
          detail="Pascal rows advance every supported counter power, including the unit column.")
    valid("Fhs.Dependent", "lift_polynomial_rows",
          z3.Implies(z3.And(x >= 0, y >= 0, p >= q, u >= v),
                     z3.And(x*y*(p-q) >= 0, p*u+q*v >= p*v+q*u)),
          logic="QF_NIA", detail="Nonnegative monomials and other known rows preserve inequality direction.")
    valid("Fhs.Dependent", "residue_evaluation",
          z3.Implies(z3.And(x == a*d+r, y == b*d+s),
                     z3.And(x+y == (a+b)*d+(r+s), x*y == (a*y+b*r)*d+r*s)),
          kind="inductive", logic="QF_NIA", som=True,
          detail="Evaluate sums and products on residues modulo d, including signed coefficients and composite d.")
    valid("Fhs.Dependent", "quotient_translation",
          z3.Implies(z3.And(d > 0, n == d*q+r, r >= 0, r < d, m == n+d*x),
                     z3.And(m == d*(q+x)+r, z3.Implies(m >= 0, q+x >= 0))),
          logic="QF_NIA", detail="An integral shift of either sign keeps the unique Euclidean remainder.")
    valid("Fhs.Dependent", "projection_transport",
          z3.Implies(z3.And(u == x, v == y, a == u, b == v),
                     z3.And(a == x, b+a == x+y, z3.Implies(x != y, b != x))),
          kind="inductive", logic="QF_LIA",
          detail="Threading parameter bindings across an edge preserves projection and swapped concatenation.")
    valid("Fhs.Static", "stride_induction",
          z3.Implies(z3.And(d > 0, q >= 0, n == d*q+r, r >= 0, r < d, p == n+d),
                     z3.And(p == d*(q+1)+r, 2*(r+d*(q+1)) + (2*r*q+d*q*(q+1)) ==
                            2*r*(q+1)+d*(q+1)*(q+2))),
          kind="inductive", logic="QF_NIA", som=True,
          detail="A step preserves residue and advances the series on r+d*i by one term.")
    valid("Fhs.Static", "residue_base_selector",
          z3.Implies(z3.And(d >= 2, r >= 0, r < d, x >= 0, x < d),
                     ((r+d-1-x) % d)/(d-1) == z3.If(x == r, 1, 0)),
          logic="QF_NIA", detail="The rotated residue selects exactly one literal base.")
    def rising(t, rank):
        return prod(t+i for i in range(rank))
    prefix = [z3.And(rising(0, rank) == 0,
                     rising(n+1, rank)-rising(n, rank) == rank*rising(n+1, rank-1))
              for rank in range(1, 10)]
    valid("Fhs.Static", "rising_prefix_induction",
          z3.And((n+d)*p-n*p == d*p, *prefix),
          kind="inductive", logic="QF_NIA", som=True,
          detail="Factor out p=(n+1)...(n+d-1). Dividing by d! gives the previous prefix at n+1.")
    valid("Fhs.Static", "prefix_combination",
          z3.Implies(z3.And(u == p+x, v == q+y, w == a+b*p+d*q),
                     z3.And(a+b*u+d*v == w+(b*x+d*y), a+b*0+d*0 == a,
                            a*(n+1) == a*n+a)),
          kind="inductive", logic="QF_NIA", som=True,
          detail="An initial value contributes a constant at rank zero. Prefix summation is linear in all terms.")
    valid("Fhs.Dependent", "weighted_square_cut",
          z3.Implies(u*v == w*w,
                     (4*a*a*u+4*a*b*w+b*b*v)*u == (2*a*u+b*w)**2),
          logic="QF_NIA", som=True,
          detail="Equality of the sorted factor lists certifies the product identity used to complete the square.")
    valid("Fhs.Dependent", "weighted_square_sign",
          z3.Implies(z3.And(u >= 0, v >= 0, u*v == w*w, s*u == (2*a*u+b*w)**2,
                            z3.Implies(u == 0, s == 4*a*a*u+4*a*b*w+b*b*v)), s >= 0),
          logic="QF_NIA", detail="A zero monomial forces the cross term to vanish. Otherwise cancel u.")
    valid("Fhs.Dependent", "power_strict_order",
          z3.Implies(z3.And(x >= y, y >= 0, p >= q, q >= 0),
                     z3.And(x*p >= y*q, z3.Implies(z3.And(x > y, p > 0), x*p > y*q))),
          kind="inductive", logic="QF_NIA",
          detail="Multiply equal positive-degree powers by their natural bases. Strict order is preserved and reflected.")
    valid("Fhs.Dependent", "exact_radix_factor",
          z3.Implies(z3.And(n == q*d+r, s == r-p*d, v == q+p, d > 0, n > 0),
                     z3.And(n == v*d+s, z3.Implies(s == 0, z3.And(v > 0, n == v*d)))),
          kind="inductive", logic="QF_NIA",
          detail="Each removed monomial preserves the quotient-remainder identity. An exact positive product has a positive cofactor.")
    digits = z3.And(d >= 1, m >= 1, q >= 0, b >= 0, b < m, r >= 0, r < d,
                    p == m*q+b, n == d*p+r)
    valid("Fhs.Dependent", "nested_radix_column",
          z3.Implies(digits, z3.And(n == (d*m)*q+(d*b+r), 0 <= d*b+r, d*b+r < d*m, q <= p)),
          logic="QF_NIA", detail="Two Euclidean witnesses give the product quotient and retain the second digit interval.")
    valid("Fhs.Dependent", "nested_radix_digits",
          z3.Implies(z3.And(digits, s == n-(d*m)*q),
                     z3.And(s == d*b+r, 0 <= r, r < d, 0 <= b, b < m)),
          logic="QF_NIA", detail="Dividing the product remainder by the first radix recovers exactly the high and low digits.")
    valid("Fhs.Dependent", "recursive_output_recheck",
          z3.Implies(z3.And(n >= 0, m >= 0, u == n+m, v == m+n, x == n+n, y == 2*n),
                     z3.And(u == v, x == y, z3.Implies(n != m, u != 2*m))),
          kind="inductive", logic="QF_LIA", detail="Swapping operands preserves concatenated length. Repeating one does not in general.")
    valid("Fhs.Static", "series_cubic",
          z3.And(0**3 == 0, z3.Implies(2*p == n*(n+1), (p+n+1)**2 == p*p+(n+1)**3)),
          kind="inductive", logic="QF_NIA", detail="The difference of successive squared triangular numbers is the next cube.")
    valid("Fhs.Static", "series_distribute",
          (a+b)*(x+y) == a*x+a*y+b*x+b*y,
          kind="inductive", logic="QF_NIA", som=True, detail="Multiply polynomial sums by distributing over both sets of terms.")
    finish = z3.Function("ai_base", z3.IntSort(), z3.IntSort())
    valid("Fhs.Static", "accumulated_base",
          z3.Implies(s == p+q, finish((a+q)+p) == finish(a+s)),
          kind="inductive", logic="QF_UFLIA", detail="Shift by one invariant step before accumulating the remaining steps, then evaluate the original base.")
    kinds = z3.Datatype("AdvancedKind")
    kinds.declare("natural")
    kinds.declare("wrap", ("head", z3.IntSort()), ("item", kinds))
    kinds = kinds.create()
    left, right = z3.Consts("ai_left ai_right", kinds)
    pair = lambda a, b: kinds.wrap(0, kinds.wrap(a, kinds.wrap(b, kinds.natural)))
    applied = lambda h, arg: kinds.wrap(h, arg)
    valid("Fhs.Syntax", "constructor_prefix",
          z3.And((applied(a, applied(b, left)) == applied(x, applied(y, right))) ==
                 z3.And(a == x, b == y, left == right),
                 applied(a, applied(b, kinds.natural)) != applied(a, kinds.natural)),
          kind="inductive", logic=None,
          detail="A supplied head and its checked prefix survive application of the remaining slots, in order.")
    valid("Fhs.Syntax", "constructor_slot_application",
          z3.And((applied(a, applied(a, left)) == applied(b, applied(b, right))) ==
                 z3.And(a == b, left == right),
                 (applied(a, pair(u,v)) == applied(b, pair(x,y))) == z3.And(a == b, u == x, v == y),
                 applied(a, left) != left),
          kind="inductive", logic=None,
          detail="Named heads preserve arity-checked ordered slots. Reapplying a head adds a distinct level.")
    valid("Fhs.Syntax", "kind_slots_injective",
          z3.And((pair(a,b) == pair(x,y)) == z3.And(a == x, b == y),
                 (pair(b,a) == pair(y,x)) == (pair(a,b) == pair(x,y))),
          kind="inductive", logic=None, detail="Ordered application arguments survive simultaneous slot permutation.")
    valid("Fhs.Syntax", "kind_template_injective",
          (kinds.wrap(a, left) == kinds.wrap(b, right)) == z3.And(a == b, left == right),
          kind="inductive", logic=None,
          detail="Each unary head retains its kind argument under composition.")
    valid("Fhs.Static", "poly_subterm_order",
          z3.Implies(z3.And(n >= 0, m > n, d >= 0), z3.And(m >= 1, n < m, d+1 > d)),
          kind="inductive", logic="QF_LIA",
          detail="A recursive call decreases constructor height independently of growth in the element kind.")
    valid("Fhs.Dependent", "integer_difference_cuts",
          z3.And((n-m)*(n-m) >= 0, (n-m)*(n-m-1) >= 0, (n-m)*(n-m+1) >= 0),
          logic="QF_NIA", detail="For any integer difference, each added quadratic row is necessary.")
    domain = z3.And(n >= 0, d >= 1)
    valid("Fhs.Dependent", "variable_divisor_exists",
          z3.Implies(domain, z3.And(n/d >= 0, n/d <= n, n == d*(n/d) + n%d, 0 <= n%d, n%d < d)),
          logic="QF_NIA", detail="A positive variable divisor supplies a natural quotient with the retained upper bound.")
    valid("Fhs.Dependent", "variable_divisor_unique",
          z3.Implies(z3.And(domain, n == q*d+r, 0 <= r, r < d, n == p*d+s, 0 <= s, s < d),
                     z3.And(q == p, r == s)),
          logic="QF_NIA", detail="Sharing a quotient is sound for equal dividend and equal positive divisor.")
    ledger.prove_sat("Fhs.Dependent", "distinct_divisors_mutant",
                     z3.And(n == 7, d == 2, m == 3, n/d != n/m), logic="QF_NIA",
                     detail="Sharing only by dividend loses the divisor.")
    ledger.prove_sat("Fhs.Dependent", "circular_domain_mutant",
                     z3.And(n >= 0, d == 0, z3.Not(z3.And(0 <= n-q*d, n-q*d < d))),
                     logic="QF_NIA", detail="At zero the quotient rows contradict each other and cannot prove their own domain.")
    valid("Fhs.Dependent", "inferred_local_shape",
          z3.Implies(z3.And(n >= 0, m >= 0, p == n, q == m, a == p, b == q),
                     z3.And(a == n, b == m, z3.Implies(n != m, a != b))),
          kind="inductive", logic="QF_LIA",
          detail="Preserving the unique input shape at every recursive edge preserves separate caller instances.")
    valid("Fhs.Dependent", "inferred_callback_shape",
          z3.Implies(z3.And(n >= 0, m >= 0, p == n, q == p, r == m, s == r),
                     z3.And(q == n, s == m)),
          kind="inductive", logic="QF_LIA", detail="Two uses of a universally shape-preserving callback compose at each input.")
    valid("Fhs.Syntax", "growing_field_depth",
          z3.Implies(z3.And(n >= 0, m >= 0, p == n+1, q == m+1),
                     z3.And(p > n, q > m, (p == q) == (n == m))),
          kind="inductive", logic="QF_LIA",
          detail="Traversing a growing edge adds one wrapper to the item, preserving distinct nesting depths.")
    valid("Fhs.Static", "offset_partition",
          z3.Implies(z3.And(n >= 0, d > 0), z3.Xor(n < d, z3.And(n >= d, n-d >= 0, (n-d)+d == n))),
          logic="QF_LIA", detail="The d literal cases and one successor tail form a disjoint total partition.")
    valid("Fhs.Static", "offset_descent",
          z3.Implies(z3.And(n >= 0, d > 0, r >= 0, r < d), z3.And(0 <= n+r, n+r < n+d)),
          kind="inductive", logic="QF_LIA", detail="Calls on the same residual plus a smaller literal decrease strictly.")
    valid("Fhs.Static", "series_successor",
          z3.And(0*(0+1) == 0, z3.Implies(2*p == n*(n+1), 2*(p+n+1) == (n+1)*(n+2))),
          kind="inductive", logic="QF_NIA", detail="The accumulated successor numerator is exactly twice the sum.")
    valid("Fhs.Static", "series_square",
          z3.And(0*1*1 == 0, z3.Implies(6*p == n*(n+1)*(2*n+1),
                                        6*(p+(n+1)*(n+1)) == (n+1)*(n+2)*(2*n+3))),
          kind="inductive", logic="QF_NIA", detail="The accumulated square numerator is exactly six times the sum.")
    valid("Fhs.Static", "series_composition",
          z3.And((p+a)+(q+b) == p+q+(a+b), d*(p+a) == d*p+d*a, d*n+d == d*(n+1)),
          kind="inductive", logic="QF_NIA",
          detail="Sums distribute over addition and invariant factors on both sides of the recursive call.")


def decisions(ledger, tmp, compile_case):
    def accept(text, *diagnostics):
        proc = compile_case(tmp, text, "--repl-check")
        require(not proc.returncode or any(e in proc.stderr for e in diagnostics), proc.stderr)
        return proc.returncode == 0

    def compare(module, prop, rows, detail):
        require(0 < len(rows) < 256 and any(x for x, _ in rows) and any(not x for x, _ in rows),
                "need both positive and negative decisions")
        key = z3.BitVec("ai_" + prop, 8)
        actual = z3.Or(*[key == i for i, (x, _) in enumerate(rows) if x])
        expected = z3.Or(*[key == i for i, (_, y) in enumerate(rows) if y])
        ledger.prove_valid(module, prop, actual == expected, kind="bounded", detail=detail)

    token = "newtype T (n :: Nat) = T Int\n"
    rows = []
    for c in (1,2,3):
        for d in (1,3):
            for delta in (0,1):
                text = token + f"""f :: (x*y==a,y*z==b,{c}*a*z*z<={d}*k) => T x -> T y -> T z -> T a -> T b -> T k -> Int
f x _ z _ b k = g x b z k
g :: ({c}*x*b*z+{delta}<={d}*k) => T x -> T b -> T z -> T k -> Int
g _ _ _ _ = 1
"""
                rows.append((accept(text,"cannot prove index constraint"),delta==0))
    compare("Fhs.Dependent","compiled_ideal",rows,
            "Shared nonlinear products transport scaled inequalities. At zero no positive margin is available.")
    rows = []
    for cond in ("ltSize 0 (sizeOf x) || ltSize 0 (sizeOf y)",
                 "not (eqSize (sizeOf x) (sizeOf y))",
                 "not (eqSize (sizeOf x) 0 && eqSize (sizeOf y) 0)",
                 "(if p then ltSize 0 (sizeOf x) else ltSize 0 (sizeOf y))"):
        for arg in ("x","y","(append x y)"):
            text = f"""import Data.Sized
f :: Bool -> Vec n Int -> Vec m Int -> Int
f p x y = if {cond} then first {arg} else 0
"""
            rows.append((accept(text,"cannot prove index constraint"),arg.startswith("(")))
    compare("Fhs.Dependent","compiled_paths",rows,"Neither arm alone proves a nonempty vector on a disjunction.")
    rows = []
    for mask in range(1,8):
        needs = ",".join(f"0<{x}" for i,x in enumerate("nmk") if mask & (1<<i))
        text = f"""import Data.Sized
rotate :: ({needs}) => Vec n Int -> Vec m Int -> Vec k Int -> Int
rotate xs ys zs =
  let f i a b c = if i>0 then g (i-1) b c a else first c
      g i a b c = h i a b c
      h i a b c = if i>0 then f (i-1) a b c else first b
  in f 4 xs ys zs
"""
        rows.append((accept(text,"cannot prove index constraint"),mask==7))
    compare("Fhs.Dependent","compiled_scc",rows,"Check every nonempty subset of a three-function cycle's premises.")
    rows = []
    for arg in ("n","2","3"):
        for k in (0,1):
            text = token + f"""type family Twice (f :: Nat -> Nat) (x :: Nat) :: Nat where
  Twice f n = f (f n)
f :: T (Twice (\\x -> x+{arg}) n) -> T (n+2*{arg}+{k})
f x = x
"""
            rows.append((accept(text,"dependent index mismatch"),k==0))
    compare("Fhs.Parser","compiled_lambda",rows,"Parsed anonymous callbacks preserve symbolic and numeric captures.")
    rows = []
    for t in ("(\\x -> n+x)","(\\n -> n+n)","(\\x -> x+x)"):
        text = token + f"""type family F (n :: Nat) :: Nat -> Nat where
  F n = {t}
f :: T (F x 3) -> T (x+3)
f x = x
"""
        rows.append((accept(text,"dependent index mismatch"),t=="(\\x -> n+x)"))
    compare("Fhs.Rename","compiled_shadow",rows,"Shadowing a formal never reads an outer index.")
    rows = []
    for term in ("a*a+3*a*b+b+1","a+b","b*b"):
        for k in (0,1):
            text = token + f"""type family F (x :: Nat) (y :: Nat) (n :: Nat) :: Nat where
  F a b 0 = {term}
  F a b (k+1) = (F a b k * (k+2)*(k+2))/((k+1)*(k+1))
f :: T (F a b n) -> T (({term})*(n+1)*(n+1)+{k})
f x = x
"""
            rows.append((accept(text,"dependent index mismatch"),k==0))
    compare("Fhs.Static","compiled_grid",rows,"Check bilinear, square and affine parameter certificates and mutations.")
    rows = []
    for period in (2,3,4,5):
        text = token + f"""type family F (n :: Nat) :: Nat where
  F 0 = 0
  F (k+1) = (F k*F k+1)%13
f :: T (F (n+{period})) -> T (F n)
f x = x
"""
        rows.append((accept(text,"dependent index mismatch"),period==4))
    for base in (2,3):
        text = token + f"""type family P (b :: Nat) (n :: Nat) :: Nat where
  P b 0 = 1
  P b (k+1) = b*P b k
f :: T (P 2 (n+m)) -> T (P 2 n * P {base} m)
f x = x
"""
        rows.append((accept(text,"dependent index mismatch"),base==2))
    compare("Fhs.Static","compiled_orbits",rows,"Power base mutations and wrong return periods must remain distinct.")
    rows = []
    for mod, period, start in ((4,2,1),(9,3,2),(13,4,0)):
        for shift in range(start+2):
            text = token + f"""type family F (n :: Nat) :: Nat where
  F 0 = 0
  F (k+1) = (F k*F k+1)%{mod}
f :: T (F (n+{shift+period})) -> T (F (n+{shift}))
f v = v
"""
            rows.append((accept(text,"dependent index mismatch"),shift>=start))
    compare("Fhs.Static","compiled_eventual",rows,"Periods hold at and beyond entry but fail one step earlier.")
    rows = []
    for prime in (2,3,5,7):
        power = "+".join("*".join([v]*prime) for v in "abcd")
        for residue in (0,1,prime):
            text = token + f"""f :: ({power}=={prime}*n,a+b+c+d=={prime}*m+{residue}) =>
     T a -> T b -> T c -> T d -> T n -> T m -> T 0 -> T 1
f _ _ _ _ _ _ t = t
"""
            rows.append((accept(text,"dependent index mismatch"),residue==1))
    compare("Fhs.Dependent","compiled_fields",rows,
            "Four-variable power and sum rows contradict exactly the nonzero residue in this matrix.")
    rows = []
    for k in (3,4,5):
        for weight in (k-1,k,k+1):
            factors = "*".join(["x"]*(k-2)+["y","z"])
            pure = ["*".join([v]*k) for v in "xyz"]
            text = token+f"""need :: ({weight}*{factors} <= {k-2}*{pure[0]}+{pure[1]}+{pure[2]}) => T x -> T y -> T z -> Int
need _ _ _ = 1
test :: T a -> T b -> T c -> Int
test a b c = need a b c
"""
            rows.append((accept(text,"cannot prove index constraint"),weight <= k))
    for k in (10**6+1,10**12+1):
        for d in (2,3,4):
            power = "*".join(["a*b"]*d)
            for delta in (-1,0,1):
                for goal, premise, expected in (
                    (f"{k} <= a*b", f"{(k-1)**d+delta} < {power}", delta >= 0),
                    (f"a*b <= {k}", f"{power} < {(k+1)**d+delta}", delta <= 0)):
                    text = token+f"""need :: ({goal}) => T a -> T b -> Int
need _ _ = 1
test :: ({premise}) => T a -> T b -> Int
test x y = need x y
"""
                    rows.append((accept(text,"cannot prove index constraint"),expected))
    for premise in ("x*y*z==0","x*x*y*z==0","x*y*z<=1"):
        text = token+f"""need :: (x+y+z<=2*d) => T x -> T y -> T z -> T d -> Int
need _ _ _ _ = 1
test :: ({premise},x<=d,y<=d,z<=d) => T x -> T y -> T z -> T d -> Int
test x y z d = need x y z d
"""
        rows.append((accept(text,"cannot prove index constraint"),premise.endswith("==0")))
    compare("Fhs.Dependent","compiled_geometric",rows,
            "Sharp weights at x=y=z=1, exact power thresholds at adjacent products, and zero factorizations.")
    rows = []
    for left in (0,1):
        for right in (0,1):
            for arm in ("a","b"):
                text = f"""import Data.Sized
data Side = L | R
pick :: ({left}<=n,{right}<=m) => Side -> Vec n Int -> Vec m Int -> Int
pick side xs ys =
  let loop i a b = if i>0 then loop (i-1) b a else case side of
                     L -> first {arm}
                     R -> first b
  in loop 2 xs ys
"""
                # The swap on the back edge requires both premises even
                # if both leaves only inspect the second input.
                rows.append((accept(text,"cannot prove index constraint"),bool(left and right)))
    for absent in ("n","m","k",""):
        requirements = ",".join(f"0<{x}" for x in ("n","m","k") if x != absent)
        text = f"""import Data.Sized
rotate :: ({requirements}) => Vec n Int -> Vec m Int -> Vec k Int -> Int
rotate xs ys zs =
  let loop i a b c = if i>0 then loop (i-1) b c a else first c
  in loop 2 xs ys zs
"""
        rows.append((accept(text,"cannot prove index constraint"),not absent))
    for relation in ("n==m","n<=m","m<=n"):
        text = token+f"""hold :: T a -> T a
hold t = t
test :: ({relation}) => Bool -> T n -> T m -> T n
test flag x y =
  let go i a b = if i>0 then go (i-1) b a else if flag then hold a else hold b
  in go 3 x y
"""
        rows.append((accept(text,"cannot prove index constraint","dependent index mismatch"),relation == "n==m"))
    compare("Fhs.Dependent","compiled_recursive_join",rows,
            "A swapped edge and both arms must meet the inferred requirements and agree on result indices.")
    rows = []
    defs = """type family Add (n :: Nat) (x :: Nat) :: Nat where
  Add n x = n+x
type family Twice (f :: Nat -> Nat) (x :: Nat) :: Nat where
  Twice f x = f (f x)
type family Shift (n :: Nat) :: Nat -> Nat where
  Shift n = Add n
type family Flag (b :: Bool) :: Nat where
  Flag False = 0
  Flag True = 1
type family OnTrue (f :: Bool -> Nat) :: Nat where
  OnTrue f = f True
type family Apply (f :: a -> b) (x :: a) :: b where
  Apply f x = f x
type family Inc (x :: Nat) :: Nat where
  Inc x = x+1
type family Compose (f :: b -> c) (g :: a -> b) (x :: a) :: c where
  Compose f g x = f (g x)
"""
    for expr, want in (("Apply (Apply Twice Inc) 3",5),("Compose Inc Flag True",2),
                       ("Twice (Add 5) 3",13),("Twice (Shift 2) 1",5),("Shift 2 6",8),
                       ("Twice (Twice (Add 3)) 9",21),("OnTrue Flag",1)):
        for delta in (0,1):
            text = token+defs+f"test :: T ({expr}) -> T {want+delta}\ntest t = t\n"
            rows.append((accept(text,"dependent index mismatch"),delta == 0))
    for arg in ("Flag","Add","unknown"):
        text = token+defs+f"test :: T (Twice {arg} 3)\ntest = T 0\n"
        rows.append((accept(text,"static index kind mismatch","expected a checked static function"),False))
    text = token+defs+"test :: T (Compose Flag Inc 2)\ntest = T 0\n"
    rows.append((accept(text,"static index kind mismatch"),False))
    text = defs+"type family Loop (n :: Nat) :: Nat where\n  Loop n = Twice Loop n\n"
    rows.append((accept(text,"recursive static function value escapes"),False))
    compare("Fhs.Rename","compiled_static_callbacks",rows,
            "Right-associated function kinds, named closures, constructor arguments and recursive captures.")
    rows = []
    for d in (1,2,3):
        a = "*".join(["(k+2)"]*d)
        b = "*".join(["(k+1)"]*d)
        target = "*".join(["(n+1)"]*d)
        for seed in (1,5):
            for delta in (0,1):
                text = token+f"""type family Pow (n :: Nat) :: Nat where
  Pow 0 = {seed}
  Pow (k+1) = (Pow k * {a})/({b})
test :: T (Pow n) -> T ({seed}*{target}+{delta})
test t = t
"""
                rows.append((accept(text,"dependent index mismatch"),delta == 0))
    for final in (36,37):
        for step in ("Late k + 14*k + 49","Late k*Late k+1"):
            bases = "".join(f"  Late {i} = {i*i}\n" for i in range(6))
            text = token+f"""type family Late (n :: Nat) :: Nat where
{bases}  Late 6 = {final}
  Late (k+7) = {step}
test :: T (Late n) -> T (n*n)
test t = t
"""
            rows.append((accept(text,"dependent index mismatch"),final == 36 and step.startswith("Late k +")))
    for delta in (0,1):
        text = token+f"""type family State (n :: Nat) :: Nat where
  State 0 = 2
  State (k+1) = (State k*State k+k)%101
test :: T (State (n+1)) -> T ((State n*State n+n+{delta})%101)
test t = t
"""
        rows.append((accept(text,"dependent index mismatch"),delta == 0))
    compare("Fhs.Static","compiled_certificates",rows,
            "Polynomial steps, incorrect seeds, coincident prefixes and opaque nonlinear one-step identities.")
    rows = []
    for d, k in ((3,10**12), (5,1234567), (7,1000), (8,21)):
        # The binomial tangent at the integer k is tight there.
        power = "*".join(["x*y"]*d)
        for delta in (-1,0,1):
            text = token+f"""need :: ({d*k**(d-1)}*x*y <= {power}+{(d-1)*k**d+delta}) => T x -> T y -> Int
need _ _ = 1
test :: T x -> T y -> Int
test x y = need x y
"""
            rows.append((accept(text, "cannot prove index constraint"), delta >= 0))
    for c in (0,1,2):
        text = token+f"""need :: (2*x*y*z+{c}*y*z <= x*x+y*y*z*z+x) => T x -> T y -> T z -> Int
need _ _ _ = 1
test :: T x -> T y -> T z -> Int
test x y z = need x y z
"""
        rows.append((accept(text, "cannot prove index constraint"), c <= 1))
    for amount in (10**3, 10**9, 10**20):
        for delta in (0,1):
            text = token+f"""lim :: (x+y+z<={3*amount+delta}) => T x -> T y -> T z -> Int
lim _ _ _ = 8
box :: ({amount}<=x,{amount}<=y,{amount}<=z,x*y*z<={amount**2*(amount+1)}) => T x -> T y -> T z -> Int
box a b c = lim a b c
"""
            rows.append((accept(text, "cannot prove index constraint"), delta == 1))
    compare("Fhs.Dependent", "compiled_polynomial_projection", rows,
            "Large exact peaks through degree 16, integral-square gaps and product-contracted boxes.")
    rows = []
    for needs in ("0<n,n<=m", "0<n", "n<=m", "0<m,n<=m"):
        for rhs in ("(append b b)", "(tabulate 0 finInt)", "a"):
            text = f"""import Data.Sized
choose :: (0<n,n<=m) => Vec n Int -> Vec m Int -> Vec n Int
choose a _ = a
run :: ({needs}) => Vec n Int -> Vec m Int -> Vec n Int
run xs ys =
  let keep i a b = if i == 0 then choose a b else keep (i-1) a {rhs}
  in keep 1 xs ys
"""
            rows.append((accept(text, "cannot prove index constraint"), needs == "0<n,n<=m" and rhs != "(tabulate 0 finInt)"))
    compare("Fhs.Dependent", "compiled_inferred_premises", rows,
            "Caller and recursive edge must separately establish both inferred premises.")
    rows = []
    heads = """data Pair a b = Pair a b
data Bush f a = Leaf a | Branch (Bush f (f a))
data Shell h f a = Done (f a) (h f a) | More (Shell h f (h f a))
"""
    for head in ("Pair", "Bush", "Maybe"):
        for param in ("Maybe", "(Pair Bool)", "(Bush Maybe)", "(Bush Bool)", "Pair"):
            text = heads+f"newtype N (x :: Shell {head} {param} Nat) = N Int\n"
            rows.append((accept(text, "expected Nat or a nonempty enumeration"),
                         head == "Bush" and param in ("Maybe", "(Pair Bool)", "(Bush Maybe)")))
    compare("Fhs.Syntax", "compiled_higher_heads", rows,
            "Validate supplied prefixes and nested slot kinds separately from residual arity.")
    rows = []
    fib = """type family Fib (n :: Nat) :: Nat where
  Fib 0 = 0
  Fib 1 = 1
  Fib (k+2) = Fib (k+1)+Fib k
"""
    a, b = 1, 0
    for offset in range(1, 9):
        a, b = b, a+b
        for delta in (0,1):
            text = token+fib+f"f :: T (Fib (n+{offset})) -> T ({a}*Fib n+{b+delta}*Fib (n+1))\nf t = t\n"
            rows.append((accept(text, "dependent index mismatch"), delta == 0))
    state = """type family State (a :: Nat) (n :: Nat) :: Nat where
  State a 0 = 2
  State a 1 = a
  State a (k+2) = ((k+1)*State a (k+1)+State a k*State a k+a)%1009
"""
    for seed in (0,3,17):
        terms = [2, seed]
        for k in range(150):
            terms.append(((k+1)*terms[-1]+terms[-2]**2+seed)%1009)
        for n in (2,9,150):
            for delta in (0,1):
                text = token+state+f"f :: T (State {seed} {n}) -> T {terms[n]+delta}\nf t = t\n"
                rows.append((accept(text, "dependent index mismatch"), delta == 0))
    for other in ("State a n", "State a (n+1)", "State (a+1) n", "Fib n"):
        text = token+fib+state+f"f :: T (State a n) -> T ({other})\nf t = t\n"
        rows.append((accept(text, "dependent index mismatch"), other == "State a n"))
    compare("Fhs.Static", "compiled_window", rows,
            "Compare symbolic coefficients, nonlinear updates and family, parameter and counter identities.")
    rows = []
    for k in (2, 7, 25, 41):
        # Direct enumeration through the positive coefficient sum includes
        # every possible counterexample by interval_root_cap.
        for delta in (-1, 0, 1):
            b, c = 3*k*k, 2*k**3+delta
            text = token+f"""need :: (x*x*x+{c} >= {b}*x) => T x -> Int
need _ = 1
test :: T x -> Int
test x = need x
"""
            rows.append((accept(text, "cannot prove index constraint"),
                         all(x**3+c >= b*x for x in range(b+1))))
    for a, b in ((1, 2000001), (2, 73), (7, 51)):
        q = b//(2*a)
        peak = max(b*x-a*x*x for x in (q, q+1))
        for delta in (-1, 0):
            text = token+f"""need :: ({a}*x*x*y*y+{peak+delta} >= {b}*x*y) => T x -> T y -> Int
need _ _ = 1
test :: T x -> T y -> Int
test x y = need x y
"""
            rows.append((accept(text, "cannot prove index constraint"), delta == 0))
    compare("Fhs.Dependent", "compiled_intervals", rows,
            "Integer extrema of cubic rows and quadratic rows in a product, including tight counterexamples.")
    rows = []
    for args in ("pair", "(b,a)"):
        for result in ("m", "n"):
            text = f"""import Data.Sized
run :: Vec n Int -> Vec m Int -> (Vec {result} Int, Vec (n+n) Int)
run xs ys =
  let walk i pair extra = case pair of
        (a,b) -> if i == 0 then (b, append a a) else walk (i-1) {args} (append extra extra)
  in walk 2 (xs,ys) xs
"""
            rows.append((accept(text, "dependent index mismatch"), args == "pair" and result == "m"))
    compare("Fhs.Dependent", "compiled_product_recursion", rows,
            "Check both fields at the call site and every recursive edge, including even iterations of a swap.")
    rows = []
    for actual, arity in (("Maybe", 1), ("Pair", 2), ("Bool", 0)):
        for slot, needed in (("f a", 1), ("f a a", 2)):
            text = f"""data Pair a b = Pair a b
data Nest f a = End a | Next (Nest f ({slot}))
newtype N (x :: Nest {actual} Nat) = N Int
"""
            rows.append((accept(text, "expected Nat or a nonempty enumeration"), arity == needed))
    for levels in range(4):
        for wraps in range(4):
            head = "('Just " if wraps > levels else "(Just "
            value = "(Branch "*levels+"(Leaf "+head*wraps+"3"+")"*(wraps+levels+1)
            text = f"""data Bush f a = Leaf a | Branch (Bush f (f a))
newtype N (x :: Bush Maybe Nat) = N Int
v :: N {value}
v = N 0
"""
            rows.append((accept(text, "enumeration index requires", "expected a Nat index"), levels == wraps))
    compare("Fhs.Syntax", "compiled_constructor_slots", rows,
            "Reject missing or surplus head applications as well as constructors of the wrong arity.")
    rows = []
    for order in (1, 2, 3, 5, 8, 16):
        values = list(range(1, order+1))
        base = "".join(f"  F {i} p = {v}\n" for i,v in reversed(list(enumerate(values))))
        step = f"  F (k+{order}) p = 2*F k p + F (k+{order-1}) p"
        if order <= 8:
            step += " + k*k + p"
        for k in range(51):
            values.append(2*values[k]+values[k+order-1]+(k*k+7 if order <= 8 else 0))
        for n in (order-1, order, 49):
            for delta in (0, 1):
                text = token+"type family F (n :: Nat) (p :: Nat) :: Nat where\n"+base+step+f"""
f :: T (F {n} 7) -> T {values[n]+delta}
f x = x
"""
                rows.append((accept(text, "dependent index mismatch"), delta == 0))
    compare("Fhs.Static", "compiled_companion", rows,
            "Compare constant-coefficient recurrences with direct iteration through order 16 at bases and larger arguments.")
    rows = []
    for modulus in (3, 4, 5, 7, 8):
        for residue in range(modulus):
            rule = token+f"""bad :: (x*x == {modulus}*y+{residue}) => T x -> T y -> T 1 -> T 2
bad _ _ v = v
"""
            rows.append((accept(rule, "dependent index mismatch"),
                         all(x*x % modulus != residue for x in range(modulus))))
    compare("Fhs.Dependent", "compiled_residue_ring", rows,
            "A contradiction is usable only for unattainable squares, including composite moduli.")
    rows = []
    for shift in ("m*(d+1)", "(d+1)*(a/2)", "(d+1)*(a%3+1)"):
        for op in ("/", "%"):
            for delta in (0, 1):
                factor = {"m*(d+1)": "m", "(d+1)*(a/2)": "a/2", "(d+1)*(a%3+1)": "(a%3+1)"}[shift]
                right = "n%(d+1)" if op == "%" else "n/(d+1)+"+factor
                text = token+f"""f :: T n -> T d -> T m -> T a -> T ((n+{shift}+{delta}){op}(d+1)) -> T ({right})
f _ _ _ _ x = x
"""
                rows.append((accept(text, "dependent index mismatch"), delta == 0))
    compare("Fhs.Dependent", "compiled_quotient_shifts", rows,
            "Moving an exact multiple through div and mod, including shifted nested quotients and remainders.")
    rows = []
    for recursive in ("forward i z w = step i w z", "forward i z w = step i z z"):
        for repeat in ("y x", "y y"):
            text = f"""import Data.Sized
run :: Vec n Int -> Vec m Int -> Vec (n+m) Int
run u v =
  let {recursive}
      step i x y = if i == 0 then append x y else forward (i-1) {repeat}
  in forward 3 u v
"""
            rows.append((accept(text, "dependent index mismatch", "cannot prove index constraint"), recursive.endswith("w z") and repeat=="y x"))
    for args in ("x y", "y x"):
        text = f"""import Data.Sized
run :: Vec n Int -> Vec m Int -> Vec n Int
run a b =
  let f i x y = if i == 0 then x else f (i-1) {args}
  in f 2 a b
"""
        rows.append((accept(text, "dependent index mismatch"), args == "x y"))
    compare("Fhs.Dependent", "compiled_forward_projection", rows,
            "Every call edge must validate the proposed permutation, including polymorphic whole arguments.")
    rows = []
    for n in (1, 2, 3):
        for m in (1, 2, 3):
            text = f"""import Data.Sized
run :: Vec {n} Int -> Vec {n} Int
run v = (v :: Vec {m} Int)
"""
            rows.append((accept(text, "dependent index mismatch"), n == m))
    compare("Fhs.Dependent", "compiled_annotation", rows, "Expression annotations check the index before erasure.")
    rows = []
    (tmp / "Nested.hs").write_text("""module Nested (Zig(..), Tag(..), Flip) where
data Zig a b = Last a b | More (Zig (Maybe b) (a,[b]))
newtype Tag (t :: Zig Nat Bool) = Z Int
type family Flip (p :: (a,b)) :: (b,a) where
  Flip (x,y) = (y,x)
""")
    for left in ("True", "False"):
        for right in ("True", "False"):
            for n in (2,3):
                text = f"""import qualified Nested as N
f :: N.Tag (N.More (N.Last (Just {left}) (N.Flip ([False],{n})))) ->
     N.Tag (N.More (N.Last (Just {right}) (2,[False])))
f v = v
"""
                rows.append((accept(text, "dependent index mismatch"), left == right and n == 2))
    compare("Fhs.Rename", "compiled_swapped_kinds", rows,
            "A qualified result-kind-polymorphic family must fill the two fields in the declared order.")
    rows = []
    for d in (2, 3, 5):
        # Each base has a different result. Indexing by d*n+r forces
        # the same symbolic quotient and a known residue on each row.
        bases = "".join(f"  Cost {i} = {i*i+1}\n" for i in range(d))
        for r in range(d):
            for delta in (0,1):
                text = token+f"""type family Cost (n :: Nat) :: Nat where
{bases}  Cost (k+{d}) = Cost k + (k+{d})
f :: T (Cost ({d}*n+{r})) -> T ({r*r+1+delta}+{r}*n+{d}*(n*(n+1)/2))
f x = x
"""
                rows.append((accept(text, "dependent index mismatch"), delta == 0))
    compare("Fhs.Static", "compiled_residue_bases", rows,
            "Independent residue-class sums for multiple offsets and nonlinear tables of initial values.")
    rows = []
    # Compare concrete calls, including counters too large for recursive
    # expansion, against direct sums independent of the closed form.
    series = """type family S (n :: Nat) :: Nat where
  S 0 = 3
  S (k+1) = S k + (k+1)
type family U (n :: Nat) :: Nat where
  U 0 = 5
  U (k+1) = U k + (2*S (k+1) + (k+1))
type family V (n :: Nat) :: Nat where
  V 0 = 0
  V (k+1) = U (k+1) + V k
"""
    acc, total, outer = 3, 5, 0
    for i in range(1001):
        if i:
            acc += i
            total += 2*acc+i
            outer += total
        if i in (0, 1, 2, 18, 32, 1000):
            for delta in (0, 1):
                text = token+series+f"f :: T (V {i}) -> T {outer+delta}\nf x = x\n"
                rows.append((accept(text, "dependent index mismatch"), delta == 0))
    compare("Fhs.Static", "compiled_prefix_combination", rows,
            "Weighted nested sums including nonzero bases agree with iteration at concrete counters.")
    rows = []
    (tmp / "Shapes.hs").write_text("""module Shapes (Nest(..), Box(..), Key(..)) where
data Box a = Box a
data Nest a = End a | Next (Nest (Box [Maybe a]))
newtype Key (t :: Nest Nat) = Key Int
""")
    for head in ("Shapes.Box", "Just"):
        for leaf in ("Just 3", "Nothing", "Just 4"):
            text = f"""import qualified Shapes
f :: Shapes.Key (Shapes.Next (Shapes.End ({head} [{leaf}]))) ->
     Shapes.Key (Shapes.Next (Shapes.End (Shapes.Box [Just 3])))
f x = x
"""
            rows.append((accept(text, "promoted payload constructor", "dependent index mismatch"),
                         head == "Shapes.Box" and leaf == "Just 3"))
    compare("Fhs.Rename", "compiled_composed_template", rows,
            "Qualified unary constructors, lists and nested Maybe payloads preserve identity across modules.")
    rows = []
    for guard in ("ltSize 0", "eqSize 0"):
        text = f"""import Data.Sized
nonempty :: (0<n) => Vec n Int -> Vec n Int
nonempty x = x
guarded :: Vec n Int -> Vec n Int
guarded x =
  let loop i v = if {guard} (sizeOf v) then nonempty v else if i == 0 then v else loop (i-1) v
  in loop 3 x
"""
        rows.append((accept(text, "cannot prove index constraint"), guard.startswith("ltSize")))
    compare("Fhs.Dependent", "compiled_conditional_result", rows,
            "A guarded return is checked with its branch facts. Equality to zero cannot discharge nonemptiness.")
    rows = []
    for counter in ("n", "m"):
        for delta in (0, 1):
            text = token + f"""type family Fold (n :: Nat) (a :: Nat) (d :: Nat) :: Nat where
  Fold 0 a d = 2*a
  Fold (k+1) a d = Fold k (a + d*(k+1)) d
f :: T (Fold {counter} a d) -> T (2*(a+d*({counter}*({counter}+1)/2))+{delta})
f x = x
"""
            rows.append((accept(text, "dependent index mismatch"), not delta))
    compare("Fhs.Static", "compiled_accumulator", rows,
            "A changing accumulator is substituted before the nonlinear or scaled base expression is evaluated.")
    rows = []
    for product, ok in (("d*e", True), ("e*d", True), ("d+e", False)):
        for lhs, rhs in (("(n/d)/e", "n/({})"), ("(n/d)%e", "(n%({}))/d"),
                         ("(n%({}))%d", "n%d"), ("d*((n/d)%e)+n%d", "n%({})")):
            src = token + f"""f :: (d>0,e>0) => T d -> T e -> T n -> T ({lhs.format(product)}) -> T ({rhs.format(product)})
f _ _ _ v = v
"""
            rows.append((accept(src, "dependent index mismatch"), ok))
    for d, e in (("d+1", "e+1"), ("d+1", "d+1"), ("d+e+1", "d+2*e+2")):
        for a, b in ((d, e), (e, d)):
            for delta in (0, 1):
                product = f"(({a})*({b})+{delta})"
                for left, right in ((f"(n%{product})%({d})", f"n%({d})"),
                                    (f"(n%{product})/({d})", f"(n/({d}))%({e})")):
                    src = token + f"""f :: T d -> T e -> T n -> T ({left}) -> T ({right})
f _ _ _ x = x
"""
                    rows.append((accept(src, "dependent index mismatch"), not delta))
    compare("Fhs.Dependent", "compiled_nested_radices", rows,
            "Nested quotient, both digits and recomposition accept either product order, reject addition.")
    rows = []
    for degree in (2, 3, 5, 9, 16):
        for strict in (True, False):
            x, y = "*".join(["x"]*degree), "*".join(["y"]*degree)
            src = token + f"""g :: ({x} < {y}) => T x -> T y -> Int
g _ _ = 1
f :: (x {'<' if strict else '<='} y) => T x -> T y -> Int
f x y = g x y
"""
            rows.append((accept(src, "cannot prove index constraint"), strict))
    for b in range(4, 10):
        src = token + f"""g :: ({b}*x*y <= 2*x*x+5*y*y) => T x -> T y -> Int
g _ _ = 1
f :: T x -> T y -> Int
f x y = g x y
"""
        rows.append((accept(src, "cannot prove index constraint"), b*b <= 40))
    compare("Fhs.Dependent", "compiled_power_order", rows,
            "Strict powers through degree 16 and integral square completion on both sides of the discriminant.")
    rows = []
    for args in ("x y", "y x", "x x", "y y"):
        for delta in (0, 1):
            src = f"""import Data.Sized
pair :: Vec n Int -> Vec m Int -> Vec (n+m+{delta}) Int
pair a b =
  let loop k x y = if k == 0 then append x y else loop (k-1) {args}
  in loop 2 a b
"""
            rows.append((accept(src, "dependent index mismatch", "cannot prove index constraint"), args in ("x y", "y x") and not delta))
    compare("Fhs.Dependent", "compiled_changing_shape", rows,
            "An inferred sum must fit every recursive edge and the enclosing call site.")
    rows = []
    for proto, value in (("[a]", "[3]"), ("(a,a)", "(3,4)"), ("Box [Maybe a]", "(Box [Just 4])")):
        for arg in ("a", "Nat"):
            src = token + f"""data Box a = Box a
data Nest a = Tip a | Down (Nest ({proto}))
type family Height (t :: Nest {arg}) :: Nat where
  Height (Tip x) = 0
  Height (Down r) = 1 + Height r
f :: T (Height (Down (Tip {value}))) -> T 1
f v = v
"""
            rows.append((accept(src, "static variable used at incompatible kinds"), arg == "a"))
    compare("Fhs.Parser", "compiled_kind_variables", rows,
            "Implicit kind parameters permit a structural call at the nested kind. A fixed Nat argument cannot change.")
    rows = []
    for term, total in (("(k+1)*(k+1)*(k+1)", "(n*(n+1)/2)*(n*(n+1)/2)"),
                        ("(k+1+a)*(k+1+a)", "n*(n+1)*(2*n+1)/6+2*a*(n*(n+1)/2)+a*a*n")):
        for delta in (0, 1):
            src = token + f"""type family S (n :: Nat) (a :: Nat) :: Nat where
  S 0 a = 0
  S (k+1) a = S k a + {term}
f :: T (S n a) -> T ({total}+{delta})
f x = x
"""
            rows.append((accept(src, "dependent index mismatch"), not delta))
    compare("Fhs.Static", "compiled_cubic_series", rows,
            "Cubes and polynomial products checked with a symbolic counter and shifted negative controls.")
    matrix = []
    for guard, positive in (("d > 0", True), ("2*d >= 1", True), ("d >= 0", False),
                            ("n%d < d", False), ("n >= 1", False), ("d >= n+1", True)):
        for delta in (0, 1):
            src = token + f"""f :: ({guard}) => T d -> T n -> T ((n/d)*d + n%d + {delta})
f _ x = x
"""
            matrix.append((accept(src, "cannot prove index divisor positive", "dependent index mismatch"),
                           positive and delta == 0))
    compare("Fhs.Dependent", "compiled_divisor_domain", matrix,
            "A variable divisor requires a non-circular proof even if the result is algebraically reducible.")
    rows = []
    for coefficient in range(3):
        for delta in (0, 1):
            src = token + f"""g :: (2*n*m+{coefficient}*n+{delta} <= n*n+m*m+{coefficient}*m) => T n -> T m -> Int
g _ _ = 1
f :: T n -> T m -> Int
f x y = g x y
"""
            n, m = z3.Ints("ai_ref_n ai_ref_m")
            oracle = z3.SolverFor("QF_NIA")
            oracle.add(n >= 0, m >= 0, 2*n*m+coefficient*n+delta > n*n+m*m+coefficient*m)
            status = oracle.check()
            require(status != z3.unknown, "inconclusive integer reference")
            rows.append((accept(src, "cannot prove index constraint"), status == z3.unsat))
    compare("Fhs.Dependent", "compiled_integer_cuts", rows, "Integral gap inequalities checked against Z3.")

    rows = []
    for capture in (False, True):
        for mutual in (False, True):
            for lhs, rhs in (("x", "y"), ("y", "x")):
                target = "other" if mutual else "step"
                result = "x" if capture else "v"
                src = f"""import Data.Sized
f :: Vec 2 Int -> Vec 3 Int -> Int
f x y =
  let step k v = if k <= 0 then {result} else {target} (k-1) (Data.Sized.map (+1) v)
      other k v = if k <= 0 then v else step (k-1) v
      both h = first (h x) + first (h y)
  in both (step 2) + first (step 2 {lhs}) + first (step 2 {rhs})
"""
                rows.append((accept(src, "dependent index mismatch"), not capture))
    compare("Fhs.Dependent", "compiled_inferred_recursion", rows,
            "Inferred recursive and mutual groups with a rank-two consumer reject a captured fixed shape.")

    (tmp / "Growing.hs").write_text("""module Growing (Rose(..), Mark(..)) where
data Rose a = Leaf a | Fork (Rose (Maybe a))
newtype Mark (r :: Rose Nat) = Mk Int
""")
    cases = ["(R.Leaf 1)", "(R.Fork (R.Leaf Nothing))", "(R.Fork (R.Leaf (Just 1)))",
             "(R.Fork (R.Fork (R.Leaf (Just Nothing))))"]
    rows = [(accept(f"""import qualified Growing as R
f :: R.Mark {x} -> R.Mark {y}
f v = v
""", "dependent index mismatch"), x == y) for x in cases for y in cases]
    compare("Fhs.Rename", "compiled_growing_fields", rows,
            "Cross-module constructor resolution preserves each wrapper and payload at the growing item kind.")

    rows = []
    for offset in (1, 2, 3, 4):
        for shift in range(offset+2):
            bases = "".join(f"  F {j} = {j}\n" for j in range(offset))
            src = "type family F (n :: Nat) :: Nat where\n" + bases + f"  F (k+{offset}) = F (k+{shift})\n"
            rows.append((accept(src, "recursive type family must consume"), shift < offset))
    compare("Fhs.Static", "compiled_offsets", rows, "Equal and increasing offsets fail the checked descent relation.")

    src = """type family Fib (n :: Nat) :: Nat where
  Fib 0 = 0
  Fib 1 = 1
  Fib (k+2) = Fib (k+1) + Fib k
type family Energy (n :: Nat) :: Nat where
  Energy 0 = 0
  Energy (k+1) = Energy k + ((k+1)*(k+1))
"""
    rows = []
    for stride, result in (("(k+1)", "n*(n+1)/2"), ("(k+1)*(k+1)", "n*(n+1)*(2*n+1)/6"),
                           ("(k+1)*a+2", "a*(n*(n+1)/2)+2*n")):
        for delta in (0, 1):
            text = token + f"""type family S (w :: Nat) (n :: Nat) :: Nat where
  S a 0 = a
  S a (k+1) = S a k + ({stride})
f :: T (S a n) -> T (a+({result})+{delta})
f v = v
"""
            rows.append((accept(text, "dependent index mismatch"), delta == 0))
    compare("Fhs.Static", "compiled_series_identities", rows, "Symbolic sums, squares and scaled sums versus shifted identities.")
    first, second, rows = 0, 1, []
    for n in range(11):
        for f, expected in (("Fib", first), ("Energy", sum(i*i for i in range(n+1)))):
            query = f"{f} {n}"
            p = compile_case(tmp, src, "--repl-kind=" + query)
            require(not p.returncode, p.stderr)
            for delta in (0, 1):
                rows.append((p.stdout.strip() == f"{query} :: Nat = {expected+delta}", not delta))
        first, second = second, first+second
    compare("Fhs.Repl", "compiled_series", rows, "Fibonacci and squares at 0..10 against independent iteration.")
