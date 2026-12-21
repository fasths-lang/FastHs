"""Selected algebraic invariants. Reals describe the equations independent
of binary64 rounding. Native tests cover actual rounding and domain checks.
"""
import z3
from proof import require


def run_all(ledger):
    def law(module, name, condition):
        ledger.prove_valid(module, name, condition, logic=None,
                           detail="Mathematical model, finite real arithmetic or integer indices.")

    a,b,c,d,x,y,w,h,p,q = z3.Reals("s_a s_b s_c s_d s_x s_y s_w s_h s_p s_q")
    i,j,n = z3.Ints("s_i s_j s_n")
    implies, both = z3.Implies, z3.And

    # Square [[b,a],[a,b-a]] and multiply by the Fibonacci transition
    # matrix once more for an odd exponent. Compare both returned pairs.
    u, v = a*(2*b-a), a*a+b*b
    law("Math.Combinatorics", "fibonacci_even_and_odd_pairs",
        both(b*a + a*(b-a) == u, (b-a)**2+a**2 == v-u,
             (b+a)*b+b*a==u+v))
    # w is the signed square root of the discriminant. Substitution
    # after clearing denominators checks both q/a and c/q independently.
    stable = -(b+w)/2
    law("Math.Polynomial", "stable_pair_satisfies_quadratic",
        implies(both(a!=0,stable!=0,w*w==b*b-4*a*c),
                both(stable*stable+b*stable+a*c==0,
                     a*c*c+b*c*stable+c*stable*stable==0)))
    law("Numeric.Stable", "scaled_hypot_square",
        implies(both(a>0,b>=0,b<=a),both(0<=b/a,b/a<=1,a*a*(1+(b/a)**2)==a*a+b*b)))
    law("Numeric.Analysis","bisection_interval_halves",
        implies(a<b,both(a<(a+b)/2,(a+b)/2<b,(a+b)/2-a==(b-a)/2,b-(a+b)/2==(b-a)/2)))
    ux, uy = z3.BitVecs("bisect_x bisect_y", 64)
    def nonzero_finite(u):
        return both(z3.Extract(62, 52, u) != 2047, z3.Extract(62, 0, u) != 0)
    def negative(u):
        return z3.fpLT(z3.fpBVToFP(u, z3.Float64()), z3.FPVal(0, z3.Float64()))
    law("Numeric.Analysis", "bisect_nonzero_sign_comparison",
        implies(both(nonzero_finite(ux), nonzero_finite(uy)),
                ((ux ^ uy) >= 0) == (negative(ux) == negative(uy))))
    poly = lambda t: ((a*t+b)*t+c)*t+d
    primitive = lambda t: a*t**4/4 + b*t**3/3 + c*t*t/2+d*t
    law("Numeric.Analysis","simpson_exact_cubic",
        z3.simplify(h/3*(poly(x)+4*poly(x+h)+poly(x+2*h)) == primitive(x+2*h)-primitive(x),som=True))
    ratio = z3.RealVal("0.6180339887498948482")
    law("Numeric.Optimization","golden_section_strictly_shrinks",
        implies(a<b,both(a<b-ratio*(b-a),b-ratio*(b-a)<a+ratio*(b-a),a+ratio*(b-a)<b)))
    # Online mean and M2, in terms of the sufficient statistics S and Q.
    m = a+(x-a)/(w+1)
    law("Numeric.Statistics","welford_sum_and_second_moment",
        implies(w>0,both(m*(w+1)==w*a+x,
                         q+(x-a)*(x-m)+(w+1)*m*m==q+w*a*a+x*x)))
    law("Numeric.Distribution","open_uniform_endpoints",
        implies(both(i>=0,i<2**52),both(0<2*i+1,2*i+1<2**53)))
    # Cumulative integer counts and corrected centered products. These
    # identities are independent of libm, binary64 rounding and convergence.
    law("Statistics.Sample", "interpolated_order_statistic_in_interval",
        implies(both(a<=b,0<=p,p<=1),both(a<=(1-p)*a+p*b,(1-p)*a+p*b<=b)))
    law("Statistics.Sample", "right_closed_histogram_index",
        implies(both(n>0,0<=i,i<=n,h>0,0<x,x<=n*h,
                     (2*i-1)*h<=2*x,2*x<=(2*i+1)*h),
                both(1<=z3.If(x>i*h,i+1,i),z3.If(x>i*h,i+1,i)<=n)))
    law("Statistics.Batch", "residual_covariance_translation",
        implies(w>0, (q-a*y-b*x+w*a*b)*w-(x-w*a)*(y-w*b)==q*w-x*y))
    law("Statistics.GLM", "givens_rotation_preserves_squared_norm",
        implies(a*a+b*b == 1, (a*x+b*y)**2+(a*y-b*x)**2==x*x+y*y))
    law("Statistics.GLM", "working_response_recovers_score",
        implies(both(d!=0,w>0,q>0),
                (w*d*d/q)*((a-b+(y-p)/d)-(a-b))==w*d*(y-p)/q))
    law("Statistics.GLM", "augmented_qr_scratch_row",
        implies(both(0<=i,i<n,0<=j,j<=n),
                both(i*(n+1)+j<n*(n+1),n*(n+1)+j<(n+1)**2)))
    # Model session keys by their integer counter, independent of the
    # UTF-8/JSON encoding. Removing one handle must not revive a stale key
    # or affect any other handle when the next object is stored.
    live = z3.Array("cran_live", z3.IntSort(), z3.BoolSort())
    after = z3.Store(z3.Store(live, i, False), n+1, True)
    law("Statistics.CRAN", "release_then_keep_fresh_handle",
        implies(both(1<=i,i<=n,1<=j,j<=n,i!=j,n<2**53),
                both(z3.Not(after[i]),after[n+1],after[j]==live[j])))
    law("Statistics.Batch", "median_candidate_ranks",
        implies(both(n>0,0<=i,i<=(n-1)/2,n/2<i+j),
                both(0<=(n-1)/2-i,(n-1)/2-i<=n/2-i,n/2-i<j)))
    law("Statistics.Inference", "welch_normalization",
        implies(both(a>0,b>0,x>=0,y>=0,x+y>0),
                (x/(x+y))**2/a+(y/(x+y))**2/b==(x*x/a+y*y/b)/(x+y)**2))
    law("Statistics.Distribution", "student_tail_symmetry",
        implies(both(0<=p,p<=1),both(p/2>=0,1-p/2>=p/2,p/2+(1-p/2)==1)))
    law("Statistics.Exact", "integer_rank_mass_telescope",
        implies(both(0<=i,i<=j,j<=n,n>0),both(j-i>=0,(j-i)+i+(n-j)==n)))
    law("Graphics.Statistics", "density_histogram_cell_area",
        implies(both(b>a,w>0),x/w/(b-a)*(b-a)==x/w))
    # In the forward butterfly, c+id is twiddle times the second value.
    law("Numeric.Signal","butterfly_energy",
        (a+c)**2+(b+d)**2+(a-c)**2+(b-d)**2==2*(a*a+b*b+c*c+d*d))
    law("Numeric.Signal","butterfly_disjoint_indices",
        implies(both(i>=0,j>=0,j<i,n>=2*i),
                both(0<=j,j<j+i,j+i<2*i,j+i<n)))
    law("Numeric.LinearAlgebra","row_elimination_preserves_solution",
        implies(both(a*x+b*y==p,c*x+d*y==q),both(
            (a-w*c)*x+(b-w*d)*y==p-w*q,(c-w*a)*x+(d-w*b)*y==q-w*p)))

    day1, day2, month1, month2 = z3.Ints("s_day1 s_day2 s_month1 s_month2")
    adjusted = lambda month, day: 30*month+z3.If(day==31,30,day)
    law("Finance.Calendar","thirty_e_360_month_order",
        implies(both(month2>month1,day1>=1,day1<=31,day2>=1,day2<=31),
                adjusted(month2,day2)>adjusted(month1,day1)))
    law("Finance.Cashflow","horner_three_cashflows",
        implies(w>0, (a+(b+c/w)/w)*w*w==a*w*w+b*w+c))
    law("Finance.FixedIncome","zero_coupon_price_duration_convexity",
        implies(both(w>0,x>0),both((x/w/w)*w*w==x,
            (2*(x/w/w))/(x/w/w)==2, (6*(x/w/w)/(w*w))/(x/w/w)==6/(w*w))))
    # a,b are discounted spot and strike, x,y the two normal CDFs.
    call, put = a*x-b*y, b*(1-y)-a*(1-x)
    law("Finance.Options","discounted_put_call_parity",call-put==a-b)
    law("Finance.Options","discounted_bounds_with_intrinsic_floor",
        implies(both(a>=0,b>=0,x>=0,x<=1,y>=0,y<=1),
                both(z3.If(call<a-b,a-b,call)<=a,z3.If(put<b-a,b-a,put)<=b)))
    law("Finance.Risk","positive_nav_drawdown_bounds",
        implies(both(a>0,x>=0,x<=a),both((a-x)/a>=0,(a-x)/a<=1)))
    law("Finance.Series","sliding_window_removes_oldest",
        implies(w>0, ((x+a)-x+y)/w==(a+y)/w))
    law("Finance.Money","opposite_fills_cost_two_fees",
        (-x*n-a)+(x*n-a)==-2*a)
    lot,qty = z3.BitVecs("lot qty",64)
    ledger.prove_valid("Finance.Money","valid_lot_division_guard",
        implies(both(lot>0,qty>0),both(lot!=0,z3.Not(both(lot==-1,qty==-(2**63))))))
    # Unnormalized solution. The two constraints reduce to these two
    # polynomial identities after multiplying by det = ac - b^2.
    det = a*c-b*b
    l, r = c-b*x, a*x-b
    law("Finance.Portfolio","budget_and_target_constraints",both(a*l+b*r==det,b*l+c*r==x*det))

    # Dual arithmetic evaluated in R[e]/e². The quotient is characterized
    # by multiplying the primal and tangent back by the divisor.
    law("Numeric.AutoDiff","quotient_reconstructs_primal_and_tangent",
        implies(b!=0,both((a/b)*b==a,(a/b)*y+((x-(a/b)*y)/b)*b==x)))
    law("Numeric.AutoDiff","product_chain_rule",
        (a+h*x)*(b+h*y)==a*b+h*(x*b+a*y)+h*h*x*y)
    law("Numeric.Quadrature","signed_symmetric_panel",
        both(((a+b)/2-(b-a)/2*x)+((a+b)/2+(b-a)/2*x)==a+b,
             implies(both(a<b,x>=-1,x<=1),both((a+b)/2-(b-a)/2*x>=a,(a+b)/2+(b-a)/2*x<=b))))
    law("Numeric.Quadrature","subdivision_error_budget",
        implies(both(h>0,p<=h/2,p>=-h/2,q<=h/2,q>=-h/2),both(p+q<=h,p+q>=-h)))
    law("Numeric.Sparse","csr_row_interval_and_next_entry",
        implies(both(0<=i,i<=j,j<=n,i<j),both(i<n,i+1<=j,0<=i+1)))
    # Strict consecutive integer columns between two endpoints whose
    # difference equals the row length minus one cannot have any holes.
    start,width,count = z3.Ints("csr_start csr_width csr_count")
    law("Numeric.Sparse","contiguity_from_monotonicity",
        implies(both(width>0,j>=0,j<width,i-start>=j,
                     (start+width-1)-i>=width-1-j),i==start+j))
    law("Numeric.Sparse","band_pair_offsets",
        implies(both(0<=i,i+1<count,width>0,0<=j,j<width,
                     0<=start,start+count+width-2<n,count*width<2**60,n<2**60),
                both(0<=i*width+j,i*width+j<(i+1)*width,(i+1)*width+j<count*width,
                     start+i+j>=0,start+i+j+1<n,i+2<=count)))
    law("Numeric.Sparse","band_four_input_overlap",
        implies(both(i>=0,i+1<count,j>=0,width-j>=4,start>=0,start+count+width-2<n),
                both(j+4<=width,start+i+j+4<n,(i+1)*width+j+3<count*width,
                     *[start+i+1+j+r==start+i+j+(r+1) for r in range(3)])))
    law("Numeric.Sparse","cg_residual_and_step",
        implies(both(b>0,c==x-a*y,p==a*q),
                both(c-w*p==x-a*(y+w*q),b*(c/b)==c)))
    law("Numeric.SVD","jacobi_rotation_length",
        implies(a*a+b*b==1,(a*x-b*y)**2+(b*x+a*y)**2==x*x+y*y))
    law("Numeric.SVD","jacobi_cross_term_annihilated",
        implies(w*(1-p*p)==p*(b-a), (a*p+w)-p*(p*w+b)==0))
    law("Numeric.Precision","pivot_elimination_equation",
        implies(both(a!=0,a*x+b*y==p),(c*x+d*y==q)==((d-c/a*b)*y==q-c/a*p)))
    # h bounds |error|_inf, a is the diagonal magnitude and b the sum
    # of off-diagonal magnitudes in a maximal-error row.
    law("Numeric.Precision","diagonal_dominance_forward_error",
        implies(both(a>b,b>=0,h>=0,p>=0,a*h<=q+b*h,q<=p*(a-b)),h<=p))
    law("Finance.YieldCurve","par_coupon_repricing",
        implies(1+w*h>0, w*x+(1+w*h)*((1-w*x)/(1+w*h))==1))
    law("Finance.YieldCurve","simple_forward_repricing",
        implies(both(a>0,b>0,h>0),b*(1+h*((a-b)/b/h))==a))
    law("Finance.Exotic","crr_discounted_expectation",
        implies(both(a>b,b<=x,x<=a),both((x-b)/(a-b)>=0,(x-b)/(a-b)<=1,
          a*((x-b)/(a-b))+b*(1-(x-b)/(a-b))==x)))
    law("Finance.Exotic","tree_children_and_spot_lattice",
        implies(both(n>0,0<=j,j<=i,i<n),
                both(0<=n+2*j-i,n+2*j-i<=2*n,j+1<=n,j<j+1)))
    # The positive tail of 2*atanh(z) from degree 21 is bounded
    # by 2*|z|^21 / (21*(1-z^2)). The same bound applies to -z.
    edge = z3.RealVal(1)/8
    law("Finance.Exotic","moneyness_tail_majorant",
        both(2*edge**21/(21*(1-edge**2))<z3.RealVal("8e-19"),
             implies(both(a>0,b>0,x*(a+b)==a-b),(1+x)*b==(1-x)*a)))
    law("Finance.Exotic","geometric_asian_log_moment",
        (a-b-w*w/2)*h/2+w*w*h/6==(a-((a+b)/2+w*w/12))*h)
    law("Finance.Rebalance","gross_and_budget_split",
        implies(h>=1,both((1+h)/2+(1-h)/2==1,(1+h)/2-(1-h)/2==h,(1-h)/2<=0)))
    clip = lambda v: z3.If(v<a,a,z3.If(v>b,b,v))
    soft = lambda v: clip(z3.If(v-x>w,v-w,z3.If(v-x < -w,v+w,x)))
    law("Finance.Rebalance","proximal_monotonicity_and_bounds",
        implies(both(a<=b,w>=0,p<=q),both(a<=soft(p),soft(p)<=soft(q),soft(q)<=b)))

    law("Numeric.AutoDiff","batch_pair_and_tail",
        implies(both(0<=i,i<n,n<=2**63-1),both(
            (n-i==1)==(i+1==n),implies(n-i>1,both(i+1<n,i+2<=n,i+2<2**63)))))
    # Reconstruct the polynomial in z=-x²/2 from the actual rounded
    # coefficients and check the regrouping and first omitted term bound.
    import math
    import re
    from pathlib import Path
    source = (Path(__file__).resolve().parents[2]/"lib/Numeric/Distribution.hs").read_text()
    coeffs = re.findall(r"p\d = (\S+) \+ z\*(\S+)",source)
    require(len(coeffs)==9, "missing central normal CDF coefficients")
    coeff = [z3.RealVal(v) for pair in coeffs for v in pair]
    pieces = [coeff[2*j]+x*coeff[2*j+1] for j in range(9)]
    group = lambda i: pieces[i]+x**2*pieces[i+1]+x**4*(pieces[i+2]+x**2*pieces[i+3])
    err = z3.RealVal("1.125")**18*z3.RealVal("0.6")/(37*math.factorial(18))
    law("Numeric.Distribution","central_cdf_estrin_and_truncation",
        both(z3.simplify(group(0)+x**8*(group(4)+x**8*pieces[8])==
                         sum(c*(x**j if j else 1) for j,c in enumerate(coeff)),som=True),
             err<z3.RealVal("2.2e-17"),
             *[z3.Abs(c*math.factorial(j)*(2*j+1)-1)<z3.RealVal("3e-16")
               for j,c in enumerate(coeff)]))
    # A normalized reduced exponential in [1/2,1) can be doubled
    # exactly without constructing exponent 0x7ff (infinity).
    sig = z3.BitVec("exp_reduced_mantissa",52)
    half = z3.Concat(z3.BitVecVal(1022,12),sig)
    doubled = z3.Concat(z3.BitVecVal(1023,12),sig)
    ledger.prove_valid("FastPrelude","exp_last_binade_exact_rescale",
        z3.fpToIEEEBV(z3.fpMul(z3.RNE(),z3.fpBVToFP(half,z3.Float64()),z3.FPVal(2,z3.Float64())))==doubled,
        logic=None)
