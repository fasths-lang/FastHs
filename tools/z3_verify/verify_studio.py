"""Scoped proof obligations for numerical and multimedia implementations.

Check source-derived primitive signatures, constants, and lane mappings.
The separate kernel TV executes actual optimized and unoptimized LLVM.
Real identities concern exact arithmetic. They do not bound FP error or
prove convergence, codec conformance, or the correctness of clang.
"""
import re
import z3 as z
from compiler_bridge import ROOT
from proof import require


def primitive(ledger):
    def source(name):
        return (ROOT / "src" / "Fhs" / (name + ".hs")).read_text()

    spec, mir = source("Spec"), source("MirCheck")
    effect = source("EffectPrim").split("runtimeEffect p\n  |", 1)[1]
    mask = [int(block.split(" = PrimKnown ", 1)[1].split()[0])
            for block in effect.split("\n  |") if 'namedOperation p "fast.mediaKernel"' in block]
    require(mask == [0], "media operation requires exact, unique local mask")
    signature = re.findall(r'strEq p "fast.mediaKernel" then Just \(\[([^]]+)\], (\w+)\)', mir)
    require(len(signature) == 1, "missing or ambiguous media signature")
    tags = {"Int": 1, "Str": 2}
    names = signature[0][0].split(", ") + [signature[0][1]]
    actual = [tags[x[1:]] for x in names]
    declared = re.search(r"^mediaBytes :: (.*)$", (ROOT/"lib/Data/Media.hs").read_text(), re.M)
    args = [tags[x] for x in declared[1].split(" -> ")]
    require(len(args) == len(actual) == 4, "media arity")
    ts = [z.BitVec("studio_ty%d" % i, 8) for i in range(4)]
    matches = lambda values: z.And(*[a == b for a, b in zip(ts, values)])
    ledger.prove_valid("Fhs.MirCheck", "media_signature_source_ffi_and_mir",
                       z.And(matches(args) == matches(actual), matches(actual) == matches([1,2,2,2])))
    def membership(text, function):
        body = text.split("\n" + function + " p =", 1)[1].split("\n\n", 1)[0]
        return re.findall(r'strEq p "([^"]+)"', body)

    supported = membership(spec, "isSupportedPrim")
    allocated = membership(spec, "isAllocPrim")
    allocated_mir = membership(mir, "isMirAllocPrim")
    for key in ("fast.mediaKernel", "fast.jacobiF64", "fast.schurF64", "fast.sparseF64"):
        require(all(ops.count(key) == 1 for ops in (supported, allocated, allocated_mir)),
                "allocation classifier mismatch for " + key)
    # Exact-name matches, including arbitrary names outside the vocabulary.
    name = z.String("studio_prim")
    family = ["fast.mediaKernel", "fast.jacobiF64", "fast.schurF64", "fast.sparseF64", "fast.matmulF64", "fast.base64", "fast.jsonColumns"]
    def selected(names):
        return z.Or(*[name == k for k in names if k in family])
    ledger.prove_valid("Fhs.Spec", "local_kernel_family_owns_result_region",
                       z.And(selected(supported) == selected(family),
                             selected(allocated) == selected(family),
                             selected(allocated_mir) == selected(family)), logic=None)
    requested = z.BitVec("studio_caller_effects", 64)
    ledger.prove_valid("Fhs.EffectPrim", "media_keeps_ambient_capabilities",
                       (requested | mask[0]) == requested)
    mutable = "fast.mediaInto"
    require(supported.count(mutable) == 1 and mutable not in allocated + allocated_mir,
            "in-place operation must not return region storage")
    state = [int(block.split(" = PrimKnown ", 1)[1].split()[0])
             for block in effect.split("\n  |") if 'namedOperation p "fast.mediaInto"' in block]
    require(state == [256], "mutable operation requires State")
    ledger.prove_valid("Fhs.EffectPrim", "media_into_needs_state",
                       ((requested | state[0]) == requested) == (z.Extract(8, 8, requested) == 1))
    sig = re.findall(r'strEq p "fast.mediaInto" then Just \(\[([^]]+)\], (\w+)\)', mir)
    decl = re.findall(r"^mediaInto :: (.*)$", (ROOT/"lib/Data/Media/Buffer.hs").read_text(), re.M)
    require(len(sig) == len(decl) == 1, "unique in-place declaration")
    tags.update(World=3, Unit=3)
    abi = [tags[x[1:]] for x in sig[0][0].split(", ") + [sig[0][1]]]
    surface = [tags[x] for x in decl[0].split(" -> ")]
    require(len(abi) == len(surface) == 6, "in-place arity")
    ts = [z.BitVec("into_ty%d" % i, 8) for i in range(6)]
    ledger.prove_valid("Fhs.MirCheck", "media_into_world_signature",
                       z.And(matches(abi) == matches(surface), matches(abi) == matches([1,2,2,2,3,1])))


def check_packed_layout(reverse):
    """Tie all three multiplication encodings to the source of both sweeps."""
    packing = reverse.split("pack n ps =", 1)[1].split("data Local", 1)[0]
    compact = " ".join(re.sub(r"--[^\n]*", "", packing).split())
    mapping = ("Input j -> emit 0 j 0 Literal _ -> emit 1 r 0 "
               "Mul j k -> if j == k then emit 7 j k "
               "else if andI (primPackedAt ops j) 7 == 1 then emit 6 j k "
               "else emit 2 j k Add j k -> emit 3 j k Sub j k -> emit 4 j k "
               "Neg j -> emit 5 j 0 _ -> panic")
    require(mapping in compact and re.findall(r"\bemit (\d+) ", compact) == list("01762345")
            and "_ -> -1" in packing and "n < 536870912 && m < 536870912" in packing
            and "emit code j k = code+8*j+shlI k 32" in packing, "packed tape layout")
    require("tag == 2 || tag == 6 || tag == 7 then Mul lhs rhs" in reverse,
            "all product encodings must expand to the same binary node")
    sweep = reverse.split("sweep lit good", 1)[1]
    arms = sweep.split("case andI op 7")[1:]
    require(len(arms) == 2 and sweep.count("j = andI 536870911 (shrI op 3)") == 2
            and sweep.count("k = shrI op 32") == 2,
            "both sweep directions must decode the same operand positions")
    for arm in arms:
        require(re.findall(r"^ +(\d+) ->", arm, re.M) == list("01267345"),
                "missing or duplicate packed operation in sweep")
    forward, backward = (" ".join(arm.split()) for arm in arms)
    require("2 -> at j*at k 6 -> at j*at k 7 -> let x = at j in x*x 3 ->" in forward,
            "product evaluation on packed operands")
    require(("2 -> back buf prev (add (add adj j (s*primPackedAt buf k)) k (s*primPackedAt buf j)) g "
             "6 -> back buf prev (add adj k (s*primPackedAt buf j)) g "
             "7 -> let v = s*primPackedAt buf j in back buf prev "
             "(primListPoke adj j ((primPackedAt adj j+v)+v)) g 3 ->") in backward,
            "pullbacks must preserve active edges in accumulation order")


def run_all(ledger):
    primitive(ledger)
    def law(module, title, statement):
        ledger.prove_valid(module, title, statement, logic=None,
                           detail="Exact algebra, bounded machine ranges or integer indices, per formula.")
    both, implies = z.And, z.Implies
    a,b,c,d,x,y,u,v,t,h,k = z.Reals("st_a st_b st_c st_d st_x st_y st_u st_v st_t st_h st_k")
    # Exact projections and scalar impulse identities, not an FP stability proof.
    f, near, far, z0 = z.Reals("sc_f sc_near sc_far sc_depth")
    law("Graphics.Scene", "look_at_translation_invariant",
        a*(x+u)+b*(y+v)+c*(t+h)-(a*u+b*v+c*h) == a*x+b*y+c*t)
    law("Graphics.Scene", "normal_perpendicular_to_input",
        a*(b*t-c*y)+b*(c*x-a*t)+c*(a*y-b*x) == 0)
    law("Graphics.Scene", "composed_scale_translation",
        a*(b*x+y)+t == (a*b)*x+(a*y+t))
    law("Graphics.Viewport", "clipped_projection_in_view",
        implies(both(f>0,near>0,far>near,z0>=near,z0<=far,h>0,
                     -h*z0<=x*f,x*f<=h*z0),
                both(h+x*f/z0>=0,h+x*f/z0<=2*h)))
    viewport = (ROOT/"native/viewport.c").read_text()
    rigid = (ROOT/"native/rigid.c").read_text()
    require("w<=16384" in viewport and "h<=16384" in viewport and
            "limit*256" in viewport and "x*256+.5" in viewport, "viewport fixed-point scale")
    # Screen coordinates and pixel centres are clamped before edge evaluation.
    size = 16384*256
    sa,sb,sc,sd = z.Ints("sc_a sc_b sc_c sc_d")
    law("Graphics.Viewport", "subpixel_signed_edge_fits_i64",
        implies(both(*[both(-size<=val,val<=size) for val in (sa,sb,sc,sd)]),
                both(sa*sb-sc*sd-1 >= -(2**63),sa*sb-sc*sd < 2**63)))
    law("Graphics.Viewport", "top_left_rule_shared_edge",
        implies(z.Or(sa!=0,sb!=0),
                z.Xor(z.Or(sb<0,both(sb==0,sa>0)),z.Or(sb>0,both(sb==0,sa<0)))))
    require("ux=b.sx-a.sx" in viewport and "base=a.d+((double)y+.5-a.sy)*gy" in viewport,
            "depth evaluation must use unsnapped coordinates")
    # Inverse-depth gradients satisfy both projected edge constraints. Clear
    # the common nonzero determinant to keep the proof polynomial.
    det = a*d-b*c
    gx, gy = x*d-y*b, y*a-x*c
    law("Graphics.Viewport", "unsnapped_depth_plane_interpolates_edges",
        both(a*gx+b*gy==x*det,c*gx+d*gy==y*det))
    w3,h3,px,py = z.Ints("sc_w sc_h sc_px sc_py")
    law("Graphics.Viewport", "framebuffer_linear_index",
        implies(both(1<=w3,w3<=16384,1<=h3,h3<=16384,0<=px,px<w3,0<=py,py<h3),
                both(0<=py*w3+px,py*w3+px<w3*h3,w3*h3<2**31)))
    require("8*n+16" in rigid and "max_pairs(w->cap)-1" in rigid and
            "r+=20" in rigid and "m->count<4" in rigid, "rigid record limits")
    law("Physics.Rigid", "pair_scratch_and_record_indices",
        implies(both(1<=sa,sa<=16384,0<=sb,sb<sa,0<=sc,sc<=8*sa+15),
                both(20*sb+19<20*sa,8*sa+16<2**31,sc<8*sa+16)))
    law("Physics.Rigid", "impulse_preserves_linear_momentum",
        implies(both(a>0,b>0),a*(u-t/a)+b*(v+t/b)==a*u+b*v))
    require("solve_fixed(b,m,1)" in rigid and "solve_fixed(a,m,-1)" in rigid and
            "b->invI.x==b->invI.y && b->invI.y==b->invI.z" in rigid,
            "fixed-contact sign and isotropic inertia guards")
    # Signed working velocity is b-a. Linear and angular increments are
    # independent of the sign until we convert back to the moving side.
    law("Physics.Rigid", "fixed_contact_signed_velocity",
        implies(z.Or(k==1,k==-1),
                both(k*u + (k*a*b-k*c*d) == k*(u+(a*b-c*d)),
                     k*(k*u+t*x)==u+k*t*x,
                     k*(k*v+h*(a*b-c*d))==v+k*h*(a*b-c*d))))
    # One component of R (k I) R^T applied to a vector, for orthonormal R.
    e1,e2,e3,f1,f2,f3 = z.Reals("ri_e1 ri_e2 ri_e3 ri_f1 ri_f2 ri_f3")
    law("Physics.Rigid", "isotropic_world_inverse_inertia",
        implies(both(a*a+b*b+c*c==1, a*e1+b*e2+c*e3==0, a*f1+b*f2+c*f3==0),
                a*k*(a*x+e1*y+f1*t)+b*k*(b*x+e2*y+f2*t)+c*k*(c*x+e3*y+f3*t)==k*x))
    law("Physics.Rigid", "normal_impulse_hits_restitution_target",
        implies(both(u<0,a>0,t>=0,t<=1),u+(-(1+t)*u/a)*a == -t*u))
    law("Physics.Rigid", "split_correction_closes_positive_residual",
        implies(both(a>=0,b>=0,a+b>0,h>0),
                b*h/(a+b)-(-a*h/(a+b))==h))
    law("Physics.Rigid", "impulse_at_center_has_zero_moment",
        both((a-a)*x-(b-b)*y==0, (b-b)*u-(c-c)*x==0, (c-c)*y-(a-a)*u==0))
    law("Physics.Rigid", "moment_is_invariant_along_impulse_line",
        (a+t*x)*y-(b+t*y)*x==a*y-b*x)
    law("Physics.Rigid", "nonnegative_contact_total",
        implies(both(a>=0,b>=0,c>=0,d>=0),a+b+c+d>=a))
    law("Physics.Rigid", "tangent_disk_clamp",
        implies(both(h>0,h*h==x*x+y*y,t>=0,t<h),
                (x*t/h)**2+(y*t/h)**2==t*t))
    deform = (ROOT/"native/deform.c").read_text()
    require("MAX_HITS=32" in rigid and "n+nh>=max_pairs(w->cap)" in rigid and
            "double ts[8]" in rigid and "index>=2*w->cap" in rigid, "sweep and joint limits")
    require("words<16*bones+14*points" in deform and "words<7+10*points+7*links" in deform,
            "deformation buffer strides")
    law("Physics.Rigid", "sweep_stable_entry_root",
        implies(both(a>0,b<0,c>=0,h>=0,h*h==b*b-a*c,(-b+h)*t==c),
                a*t*t+2*b*t+c==0))
    law("Physics.Rigid", "sweep_breakpoints_and_joint_storage",
        implies(both(0<=sa,sa<=3,0<=sb,sb<2*16384),both(2+2*sa<=8, sb<32768)))
    law("Physics.Rigid", "joint_mass_weighted_anchor_closure",
        implies(both(a>=0,b>=0,a+b>0), x-b*x/(a+b)-a*x/(a+b)==0))
    law("Graphics.Deform", "xpbd_linearized_residual",
        implies(both(h>=0,a>=0,a+h>0,(a+h)*t == -x-h*y), x+a*t+h*(y+t)==0))
    law("Graphics.Deform", "xpbd_pinned_particle",
        implies(a==0,x+a*t*u==x))
    law("Graphics.Deform", "signed_volume_translation",
        ((x+t)-(a+t))*b+((y+t)-(u+t))*c==(x-a)*b+(y-u)*c)
    law("Graphics.Deform", "normalized_skin_translation",
        implies(a+b+c+d>0,(a*(x+t)+b*(y+t)+c*(u+t)+d*(v+t))/(a+b+c+d)
                ==(a*x+b*y+c*u+d*v)/(a+b+c+d)+t))
    law("Graphics.Deform", "parent_pivot_affine_composition",
        a*(b*(x-u)+u)+v==a*b*x+a*(u-b*u)+v)
    require("words<11*n+55*m" in deform and "if (++slot==8*m)" in deform,
            "subdivision scratch layout and probe wrap")
    law("Graphics.Deform", "subdivision_edges_and_arena",
        implies(both(4<=sa,sa<=1000000,1<=sb,sb<=500000,0<=sc,sc<=4*sb),
                both(sc<8*sb,sa+sb+sc<=sa+5*sb,
                     3*sa+4*sb+3*(sa+5*sb)+16*sb+5*sa+8*sb+3*sc<=11*sa+55*sb,
                     8*(11*sa+55*sb)<2**31)))
    law("Graphics.Deform", "catmull_clark_boundary_midpoints",
        (6*x+a+b)/8 == x/2+((x+a)/2+(x+b)/2)/4)
    tracer = (ROOT/"native/pathtrace.c").read_text()
    require("gap>speed*(h->time-t)" in rigid and "angular*h.time" in rigid and
            "iteration<160" in rigid, "angular sweep bounds")
    law("Physics.Rigid", "fixed_separating_plane_advance",
        implies(both(h>=0,x>0,a>=0,b>=0,c>=0,a+b+c>0,h*(a+b+c)<=x),
                x-h*a>=h*b+h*c))
    law("Physics.Rigid", "angular_tip_speed_bound",
        (a*y-b*x)**2+(b*t-c*y)**2+(c*x-a*t)**2+(a*x+b*y+c*t)**2 ==
        (a*a+b*b+c*c)*(x*x+y*y+t*t))
    law("Physics.Rigid", "half_turn_quaternion_doubling",
        (a*a-b*b)**2+(2*a*b)**2==(a*a+b*b)**2)
    before_sweep = rigid.split("static int tick(",1)[1].split("nh=sweep(",1)[0]
    require("update_bounds(b+i)" in before_sweep, "refresh projected bounds before CCD")
    law("Physics.Rigid", "rebuilt_sweep_gap_translation",
        ((x+t)-a)-((y+t)+b)==(x-a)-(y+b))
    require("7+16*points+7*links+11*balls" in deform and "table+2*n" in deform and
            "words<3+7*n" in deform, "contact and IK buffer layout")
    law("Graphics.Deform", "self_contact_hash_storage",
        implies(both(1<=sa,sa<=100000,0<=sb,sb<sa,0<=sc,sc<=600000,0<=sd,sd<=16384),
                both(2*sa+4*sb+3<6*sa,8*(7+16*sa+7*sc+11*sd)<2**31)))
    law("Graphics.Deform", "coupling_opposite_momentum",
        implies(both(a>0,b>0), (a*t)/a+(-b*t)/b==0))
    require("27*boxes+10*tris" in deform and "spans=faces+3*count" in deform and
            "faces+10*tris" in deform, "surface contact and OBB workspace")
    law("Graphics.Deform", "swept_feature_balance",
        both(t+(x+y-1)*t-x*t-y*t==0,(1-x)*t+x*t+(y-1)*t-y*t==0))
    law("Graphics.Deform", "surface_scratch_disjoint",
        implies(both(1<=sa,sa<=200000,0<=sb,sb<sa,0<=sc,sc<sd,sd<=16384),
                both(3*sa+7*sb+6<10*sa,27*sc+26<27*sd)))
    law("Graphics.Deform", "box_normal_effective_mass",
        implies(both(a>0,b>=0,c>=0),a+b+c>0))
    require("used+2>2*count" in deform and "words<used+26*(total+count)" in deform
            and "double times[4]" in deform, "mesh BVH and cubic contact bounds")
    law("Graphics.Deform", "mesh_node_arena",
        implies(both(0<=sa,sa<2*sb,sb<=500000),10*sb+8*sa+7<26*sb))
    law("Graphics.Deform", "moving_frame_support",
        implies(both(a>0,b>0,t>=0,t<a/b),a-b*t>0))
    law("Graphics.Deform", "cubic_bernstein_hull",
        implies(both(a>0,b>0,c>0,h>0,t>=0,t<=1),
                a*(1-t)**3+3*b*t*(1-t)**2+3*c*t*t*(1-t)+h*t**3>0))
    require("stride=prepare==1?0:prepare==2?7:3" in tracer and
            "words<13*width*height" in tracer and "V r[16]" in tracer,
            "material registers and filter arena")
    law("Graphics.PathTrace", "graph_register_dependencies",
        implies(both(0<=sa,sa<sb,sb<=16),sa<16))
    law("Graphics.PathTrace", "filter_two_rgb_planes_and_guides",
        implies(both(0<=sa,sa<sb),both(3*sb+7*sa+6<10*sb,10*sb+3*sa+2<13*sb)))
    require("words<offset+extra+13*width*height" in tracer and
            "levels?rgb+3*width*height:rgb" in tracer, "filtered native frame layout")
    law("Graphics.PathTrace", "mapped_frame_arena",
        implies(both(1<=sa,sa<=500000,1<=sb,sb<=65536,1<=sc,sc<=8192*8192),
                both(28+34*sa+7*(sa-1)+6<28+41*sa,
                     28+41*sa+8*(sb-1)+7<28+41*sa+8*sb,
                     8*(28+41*sa+8*sb+13*sc)<2**33)))
    law("Graphics.PathTrace", "positive_filter_preserves_range",
        implies(both(a>=0,b>=0,a+b>0,x>=0,x<=1,y>=0,y<=1),
                both(a*x+b*y>=0,a*x+b*y<=a+b)))
    law("Graphics.Deform", "ik_fixed_segment_length",
        implies(both(x*x+y*y+t*t==1,h>=0),
                ((a+h*x)-a)**2+((b+h*y)-b)**2+((c+h*t)-c)**2==h*h))
    law("Graphics.Deform", "ik_backward_row_indices",
        implies(both(2<=sa,sa<=4096,1<=sb,sb<sa),
                both(7*sb-3>=0,3+7*sb+6<3+7*sa)))
    require("28+34*n+3*width*rows" in tracer and "used+2>2*n" in tracer and
            "4*(mid-from)<end-from" in tracer and "stack[64]" in tracer,
            "trace arena and BVH depth")
    law("Graphics.PathTrace", "trace_band_offsets",
        implies(both(1<=sa,sa<=500000,1<=sb,sb<=8192,1<=sc,sc<=8192,0<=sd,sd<sc),
                both(28+34*sa+3*(sb*sd+sb-1)+2<28+34*sa+3*sb*sc,
                     8*(28+34*sa+3*sb*sc)<2**31)))
    law("Graphics.PathTrace", "balanced_bvh_children",
        implies(both(sa>=5,sb>0,sb<sa,4*sb>=sa,4*(sa-sb)>=sa),
                both(4*sb<=3*sa,4*(sa-sb)<=3*sa)))
    law("Graphics.PathTrace", "bvh_pending_stack_depth",
        implies(both(1<=sa,sa<=500000,4**62*sb<=3**62*sa),sb<1))
    law("Graphics.PathTrace", "bounded_tone_map",
        implies(x>=0,both(x/(1+x)>=0,x/(1+x)<1)))
    law("Graphics.PathTrace", "dielectric_transmitted_direction",
        implies(both(x*x+y*y==1,t>=0,t*t==1-a*a*(1-y*y)), (a*x)**2+t*t==1))
    law("Graphics.PathTrace", "dielectric_fresnel_probability",
        implies(both(0<=x,x<=1,0<=y,y<=1),both(x+(1-x)*y>=0,x+(1-x)*y<=1)))
    law("Graphics.PathTrace", "cosine_ray_unit_length",
        implies(both(x*x+y*y<1,t*t==1-x*x-y*y),x*x+y*y+t*t==1))
    law("Graphics.Deform", "skin_and_soft_record_limits",
        implies(both(1<=sa,sa<=1000000,0<=sb,sb<sa,1<=sc,sc<=4096,0<=sd,sd<=600000),
                both(16*sc+14*sb+13<16*sc+14*sa,8*(16*sc+14*sa)<2**31,
                     7+10*sb+9<7+10*sa,8*(7+10*sa+7*sd)<2**31)))
    i,j,n,m,r,p,q = z.Ints("st_i st_j st_n st_m st_r st_p st_q")

    # Read the instruction constants and lane selectors from the pinned C file.
    src = (ROOT/"rt/media.inc").read_text()
    into = src.split("int64_t fast_rt_media_into(", 1)[1]
    run = src.split("static void media_run(", 1)[1].split("void fast_rt_media_kernel", 1)[0]
    require("fast_rt_alloc" not in into+run and
            all(t in into for t in ("dl!=al", "!media_valid(op,al,bl)",
                                    "!media_compatible(dst,dl,a,al)", "!media_compatible(dst,dl,b,bl)",
                                    "return (0-(uintptr_t)dst)&63;")), "buffer checks and alignment")
    ptr = z.BitVec("media_base", 64)
    off = (-ptr) & 63
    law("rt/media.inc", "cache_line_offset", both(z.ULE(off, 63), ((ptr+off) & 63) == 0))
    law("Data.Media.Buffer", "aligned_subview_fits",
        implies(both(n > 0, n <= 2**63-64, i >= 0, i <= 63), both(i+n <= n+63, n+63 < 2**63)))
    compatible = z.Or(n == 0, m == 0, z.If(p == q, n == m, z.If(p < q, q-p >= n, p-q >= m)))
    law("rt/media.inc", "no_partial_overlap", implies(both(n >= 0, m >= 0),
        compatible == z.Or(n == 0, m == 0, both(p == q, n == m), p+n <= q, q+m <= p)))
    law("rt/media.inc", "in_place_xyz_independent_points",
        implies(both(i >= 0, i < j, j < n, p >= 0, p < 3, q >= 0, q < 3), p*n+i != q*n+j))
    mul = src.split("__m256i media_product",1)[1].split("}",1)[0]
    bias, factor = map(int, re.findall(r"_mm256_set1_epi16\((\d+)\)", mul))
    mask = list(map(int, src.split("_mm256_setr_epi8(",1)[1].split(")",1)[0].split(",")))
    require(len(mask) == 32 and "_mm256_mulhi_epu16" in mul, "bad premultiply constants")
    octets = [z.BitVec("st_px%d" % index,8) for index in range(32)]
    def shuffle(index):
        selector = mask[index]
        return (z.BitVecVal(0,8) if selector & 128 else
                octets[(index//16)*16+(selector & 15)])
    ledger.prove_valid("rt/media.inc","avx2_shuffle_alpha_both_halves", both(*[
        z.Concat(shuffle(i+1),shuffle(i)) == z.ZeroExt(8,octets[(i//4)*4+3])
        for i in range(0,32,2)]))
    r0,g0,b0,a0 = z.BitVecs("st_r st_g st_b st_a",8)
    rb = z.Concat(z.BitVecVal(0,8),b0,z.BitVecVal(0,8),r0)
    ga = z.Concat(z.BitVecVal(0,8),a0,z.BitVecVal(0,8),g0)
    ledger.prove_valid("rt/media.inc","avx2_interleave_rgba", (rb | ga << 8) == z.Concat(a0,b0,g0,r0))
    law("rt/media.inc","rounded_div255_product_high_half",
        implies(both(p>=0,p<=255*255),both(p+bias < 65536,
                (p+bias)*factor < 2**32,(p+bias)*factor/65536 == (p+127)/255)))
    require(all(t in src for t in ("op==5 ? media_over_straight", "if (over!=1) src=media_scale(src,alpha,1)",
                                    "if (op!=3 && j!=3) s=(s*alpha+127)/255",
                                    "s+((unsigned char)b[i+j]*(255-alpha)+127)/255")),
            "review fused straight-alpha operation")
    # p and q bound the products of a byte with alpha and its complement.
    # Both rounded contributions fit together even for an untrusted background.
    rounded_s, rounded_d = (p+127)/255, (q+127)/255
    law("rt/media.inc", "straight_over_two_rounded_terms_fit_one_byte",
        implies(both(0<=i, i<=255, 0<=p, p<=255*i, 0<=q, q<=255*(255-i)),
                both(0<=rounded_s, rounded_s<=i, 0<=rounded_d, rounded_d<=255-i,
                     rounded_s+rounded_d<=255, (i*255+127)/255 == i, i+rounded_d<=255)))
    require(all(t in src for t in ("i<=bytes-576; i+=64", "__builtin_prefetch(a+i+512)",
                                    "if (over) __builtin_prefetch(b+i+512)", "block=1<<20",
                                    "bytes<2*block", "bytes&~(int64_t)31", "split=end-block",
                                    "media_mix_range(out+split,a+split,b+split,block)",
                                    "media_mix_range(out,a,b,split)")), "review media span constants")
    law("rt/media.inc", "prefetch_and_pair_in_input", implies(
        both(0<=i, i<=n-576, n<2**63, 0<=j, j<64),
        both(i+j<n, i+512+j<n, i+64<=n)))
    block = 2**20
    end = 32*(n/32)
    split = end-block
    law("rt/media.inc", "pcm_split_exactly_once_including_tail", implies(
        both(2*block<=n, n<2**63, n%2==0, 0<=i, i<n),
        both(split>=block, split%32==0, end<=n, n-end<32, (n-end)%2==0,
             z.Sum(z.If(i<split,1,0), z.If(both(split<=i,i<split+block),1,0),
                   z.If(end<=i,1,0)) == 1)))
    law("rt/media.inc","every_vector_and_tail_in_range",
        implies(both(n>=0,n<2**63,n%4==0),both(32*(n/32)<=n,n%32<=28,(n%32)%4==0)))
    sx, sy = z.BitVecs("studio_x16 studio_y16",16)
    ss = z.SignExt(1,sx)+z.SignExt(1,sy)
    wrapped = sx+sy
    saturated = z.If(ss>32767,z.BitVecVal(32767,16),
                     z.If(ss < -32768,z.BitVecVal(32768,16),z.Extract(15,0,ss)))
    hw = z.If(both(sx>=0,sy>=0,wrapped<0),z.BitVecVal(32767,16),
              z.If(both(sx<0,sy<0,wrapped>=0),z.BitVecVal(32768,16),wrapped))
    ledger.prove_valid("rt/media.inc","signed_pcm16_saturating_overflow",hw == saturated)
    law("Data.Media","xyz_byte_planes_and_matrix_coefficients",
        implies(both(0<=i,i+4<=n,n<=((2**63-1)//24),0<=j,j<3),
                both(8*(i+j*n)>=0,8*(i+j*n+4)<=24*n,24*n<2**63,8*(4*j+4)<=96)))
    require("i<=n-264" in src and src.count("+8*(i+256+j*n)") == 2, "review XYZ lookahead")
    law("Data.Media", "xyz_prefetch_in_plane",
        implies(both(0<=i,i<=n-264,n<=((2**63-1)//24),0<=j,j<3),
                both(8*(i+256+j*n)+64<=8*(j+1)*n,8*(j+1)*n<=24*n,24*n<2**63)))
    law("Graphics.Image","over_channel_stays_premultiplied",
        implies(both(0<=i,i<=p,p<=255,0<=j,j<=q,q<=255),
                both(i+(j*(255-p)+127)/255 <= p+(q*(255-p)+127)/255,
                     p+(q*(255-p)+127)/255<=255)))
    law("Graphics.Draw","line_clipping_intermediate_fits_signed_word",
        implies(both(0<=x,x<=2**30,-2**30<=y,y<=2**30,0<=d,d<=2**29),
                both(x*y+d>=-(2**63),x*y+d<2**63)))
    law("Graphics.ThreeD","compose_affine_component",
        a*(b*x+c*y+d)+u*(v*x+t*y+h)+k ==
        (a*b+u*v)*x+(a*c+u*t)*y+(a*d+u*h+k))
    law("Graphics.Mesh","perspective_depth_inside_triangle",
        implies(both(x>=0,y>=0,x+y<=1,a>0,b>0,c>0),
                x*a+y*b+(1-x-y)*c>0))
    law("Graphics.Mesh","edge_plane_intersection",
        implies(both(a<t,t<b), (1-(t-a)/(b-a))*a+((t-a)/(b-a))*b==t))
    law("Graphics.Plot","viewport_endpoints",
        implies(both(b>a,a<=x,x<=b,n>=2),both((x-a)*(n-1)>=0,(x-a)*(n-1)<=(b-a)*(n-1))))
    law("Media.PNG","stored_block_and_complement",
        implies(both(0<n,n<=65535),both(n+65535-n==65535,0<=65535-n,65535-n<65536)))
    law("Media.PNG","adler_4096_byte_chunk_no_signed_overflow",
        implies(both(0<=p,p<65521,0<=q,q<65521),
                q+4096*(p+4096*255)<2**63))
    pitch = ((3*n+3)/4)*4
    law("Media.Bitmap","bgr_row_and_padding",
        implies(both(n>0,0<=i,i<n),both(3*i+3<=pitch,pitch-3*n<=3,pitch%4==0)))
    law("Media.Video","limited_luma_and_chroma",
        implies(both(0<=p,p<=255,0<=q,q<=255,0<=r,r<=255),
                both((66*p+129*q+25*r+128)/256<=219,
                     (112*r-38*p-74*q+128)/256>=-112,(112*r-38*p-74*q+128)/256<=112,
                     (112*p-94*q-18*r+128)/256>=-112,(112*p-94*q-18*r+128)/256<=112)))
    law("Audio.Signal","resampling_source_and_phase",
        implies(both(n>=0,r>0,m>0,n*r<2**63,0<=i,i*m<n*r),
                both(i*m>=0,i*m<2**63,i*m/r<n,(i*m)%r>=0,(i*m)%r<r)))
    law("Media.Wave","riff_even_padded_chunk_progress",
        implies(both(i>=0,i%2==0,n>=0,p==i+8+n+n%2,p<=2**32+7),
                both(p>i,p%2==0,i+8+n<=p,p<2**63)))

    law("Numeric.AutoDiff","terminal_reciprocal_quotient_rule",
        implies(b!=0, ((u-a*(1/b)*v)*(1/b))*b*b == u*b-a*v))
    ad = (ROOT/"lib/Numeric/AutoDiff.hs").read_text()
    require("Dual (a/b) ((u*b-v*a)/(b*b))" in ad, "review direct quotient rule")
    law("Numeric.AutoDiff","direct_quotient_real_arithmetic",
        implies(b!=0, (u*b-v*a)/(b*b) == (u-(a/b)*v)/b))
    require("andI n (-16)" in ad and "else go (i+16)" in ad, "review paired derivative blocks")
    law("Numeric.AutoDiff","two_eight_lane_updates",
        implies(both(0<=i,i<n,n<2**63), both(
            8*(n/8)==16*(n/16)+z.If(n%16<8,0,8),
            z.If(i<16*(n/16),both(16*(i/16)+15<n, i%16%8==i%8),
                 i-16*(n/16)<16))))
    law("Numeric.AutoDiff","batch_partition_eight",
        implies(both(0<=i,i<n,n<2**63),both(
          8*(n/8)+n%8==n,n%8<8,
          z.If(i<8*(n/8),both(8*(i/8)+7<n,i%8+8*(i/8)==i),i-8*(n/8)<8))))
    ordered = (ROOT/"lib/Numeric/AutoDiff.hs").read_text().split(
        "sumDerivatives f input n =", 1)[1].split("in go 0 0", 1)[0]
    require("else if n-i < 8 then rest i s" in ordered and "else go (i+8)" in ordered,
            "review ordered derivative loop bounds")
    offsets = [0] + [int(v) for v in re.findall(r"diff f \(input \(i\+(\d+)\)\)", ordered)]
    require(offsets == list(range(8)), "review ordered derivative lane order")
    law("Numeric.AutoDiff", "ordered_derivative_block_indices",
        implies(both(i>=0, i<n, n<2**63, n-i>=8),
                both(i+8<=n, i+8<2**63, *[both(i+j>=0, i+j<n) for j in offsets])))
    ix, count = z.BitVecs("st_index st_count", 64)
    ledger.prove_valid("Numeric.AutoDiff", "signed_i32_index_only_in_small_batches",
        implies(both(ix>=0,ix<count,count<=2**31),
                both(ix & 2147483647 == ix,z.SignExt(32,z.Extract(31,0,ix))==ix)))
    ledger.prove_sat("Numeric.AutoDiff", "unconditional_narrowing_loses_indices",
        both(ix==2**31,ix<count,count>0,ix & 2147483647 != ix))
    law("Numeric.Reverse","product_adjoint_duality",
        k*(u*y+x*v)==(k*y)*u+(k*x)*v)
    # Tangent of adjoint s*y at an operand, with ds=h and dy=v.
    law("Numeric.Reverse","forward_over_reverse_shared_operand",
        (h*x+k*u)+(h*x+k*u) == 2*h*x+2*k*u)
    law("Numeric.Reverse","tape_dependency_initialized_and_consumed_later",
        implies(both(0<=i,i<j,j<n),both(i<n,n-1-i>n-1-j)))
    # Validate the closed set of arithmetic opcodes and both implementations
    # of a multiply pullback, including aliasing of two input indices.
    reverse = (ROOT/"lib/Numeric/Reverse.hs").read_text()
    unary = re.findall(r"^  E(\w+) -> (\w+) i$", reverse, re.M)
    require(len(unary) == 18 and len(set(unary)) == 18 and all(a == b for a,b in unary),
            "unary expression lowering")
    for op,_ in unary:
        require("          "+op+" x -> prev x" in reverse and
                "    "+op+" i ->" in reverse, "missing unary node validation or derivative")
    require("Visit a:Visit b:Combine op:rest" in reverse and "emitBinary op j k):rest" in reverse and
            re.findall(r"^  (\w+) -> (\w+) i j$", reverse, re.M) ==
            [("Plus","Add"),("Minus","Sub"),("Times","Mul"),("Divide","Div")],
            "binary expression evaluation order")
    # A Visit charges one unit. An Emit may reuse a completed node.
    # i is the next node index, j is the number of pending emissions.
    left = z.Int("st_expr_left")
    before = both(n>0, n<2**63, i>=0, j>=0, left>=0, i+j+left<=n)
    law("Numeric.Reverse","expression_descent_charged_before_expansion",
        implies(both(before,left>=1),
                both(i+j+1+(left-1)<=n,2*(left-1)+j+1 < 2*left+j,
                     i+1<2**63,j+1<2**63)))
    law("Numeric.Reverse","expression_emission_or_reuse",
        implies(both(before,j>=1), both(i+1+j-1+left<=n,i+j-1+left<n,
                                        2*left+j-1<2*left+j,i+1<2**63)))
    require("if sameNode p q then j else -1" in reverse and
            "sameNode (Literal a) (Literal b) = f64ToBits a == f64ToBits b" in reverse and
            "slot = andI (m-1) key" in reverse, "an index collision cannot establish equality")
    key, cap = z.BitVecs("st_expr_key st_expr_capacity",64)
    ledger.prove_valid("Numeric.Reverse","expression_cache_slot_bound",
                       implies(both(cap >= 8, cap <= 4096), z.ULT(key & (cap-1), cap)))
    ledger.prove_sat("Numeric.Reverse","opposite_signed_zeros_share_slot",
                     both(key==0,cap==8,
                          key & (cap-1) == (key ^ 2**63) & (cap-1),
                          key != key ^ 2**63))
    stack = z.Array("st_expr_stack", z.IntSort(), z.IntSort())
    pushed = z.Store(z.Store(stack,p,i),p+1,j)
    law("Numeric.Reverse","left_then_right_binary_stack_order",
        both(z.Select(pushed,p)==i,z.Select(pushed,p+1)==j))
    ledger.prove_sat("Numeric.Reverse","reversed_stack_breaks_subtraction",
                     both(i==2,j==5,z.Select(pushed,p+1)-z.Select(pushed,p)!=i-j))
    law("Numeric.AutoDiff","tanh_derivative_from_negative_exponential",
        implies(both(x>=0,x<=1),
                (2*x)**2+(1-x*x)**2==(1+x*x)**2))
    law("Numeric.Reverse","tanh_second_order_chain",
        (-v)*(1+x)*u+(1-x)*v*u == -2*x*v*u)
    law("Numeric.AutoDiff","atan_scaled_tangent",
        implies(x!=0,(u/x)/(x+1/x)*(1+x*x)==u))
    law("Numeric.Reverse","asinh_inverse_scale",
        implies(both(x>1,t>0,t*t==1+1/(x*x)),
                ((1/x)/t)**2*(1+x*x)==1))
    law("FastPrelude","asinh_rationalized_increment",
        implies(both(x>=0,t>=1,t*t==1+x*x),1+x+x*x/(1+t)==x+t))
    law("FastPrelude","acosh_factored_radicand",
        implies(x>=1,both((x-1)*(x+1)==x*x-1,(x-1)*(x+1)>=0)))
    law("FastPrelude","atanh_nonnegative_increment",
        implies(both(x>=0,x<1),1+2*x/(1-x)==(1+x)/(1-x)))
    check_packed_layout(reverse)
    tag, lhs, rhs = z.BitVecs("st_tag st_lhs st_rhs",64)
    word = tag + 8*lhs + (rhs<<32)
    ledger.prove_valid("Numeric.Reverse","compact_arithmetic_opcode_and_both_operands",
        implies(both(z.ULT(tag,8),z.ULT(lhs,2**29),z.ULT(rhs,2**29)),
                both(word >= 0,word & 7 == tag,z.LShR(word,3) & 536870911 == lhs,
                     z.LShR(word,32) == rhs)))
    ledger.prove_sat("Numeric.Reverse","ninth_tag_corrupts_first_operand",
        both(tag==8,lhs==0,rhs==0,(z.LShR(word,3) & 536870911)!=lhs))
    ledger.prove_sat("Numeric.Reverse","out_of_range_first_operand_corrupts_second",
        both(lhs == 2**29,rhs == 0,tag == 2,z.LShR(word,32)!=rhs))
    adj = z.Array("st_adj", z.IntSort(), z.RealSort())
    vals = z.Array("st_val", z.IntSort(), z.RealSort())
    def accumulate(vec, idx, amount):
        return z.Store(vec, idx, vec[idx]+amount)
    left = k*vals[j]
    reference = accumulate(accumulate(adj,i,left),j,k*vals[i])
    law("Numeric.Reverse","literal_left_omits_only_the_constant",
        implies(both(i!=j,n!=i),accumulate(adj,j,k*vals[i])[n]==reference[n]))
    square = z.Store(adj,i,(adj[i]+left)+left)
    law("Numeric.Reverse","aliasing_square_keeps_both_edges",
        implies(i==j, square==reference))
    law("Numeric.Reverse","multiply_distinct_operands_no_clobber",
        implies(i!=j, both(reference[i]==adj[i]+k*vals[j],
                           reference[j]==adj[j]+k*vals[i],
                           implies(both(n!=i,n!=j),reference[n]==adj[n]))))
    law("Numeric.Reverse","dual_product_pullback_gives_hessian_action",
        (h*y+k*v)*a+(h*x+k*u)*b == h*(a*y+b*x)+k*(a*v+b*u))
    law("Numeric.QuasiNewton","two_loop_secant_on_curvature_pair",
        implies(a*b!=0,(x+a*((b*a)/(a*b)-(b*x)/(a*b)))==a))
    law("Numeric.Boundary","thomas_elimination_preserves_row",
        implies(both(x==v-u*y,a*x+b*y+c*t==d),(b-a*u)*y+c*t==d-a*v))
    poly = (1-t)**2*(1+2*t)*a + t**2*(3-2*t)*b+h*t*(1-t)*((1-t)*u-t*v)
    deriv = 6*t*(1-t)*(b-a)+h*((1-t)*(1-3*t)*u+t*(3*t-2)*v)
    at = lambda e, value: z.substitute(e,(t,z.RealVal(value)))
    law("Numeric.Interpolation","hermite_values_and_slopes",
        both(at(poly,0)==a,at(poly,1)==b,at(deriv,0)==h*u,at(deriv,1)==h*v))
    # Generate the order-one consistency equations from the actual weights.
    ode = (ROOT/"lib/Numeric/ODE.hs").read_text()
    def weights(part):
        return [z.RealVal(f) for f in re.findall(r"\((-?\d+/\d+),k\d\)", part)]
    high = weights(ode.split("let next =",1)[1].split("k7 <-",1)[0])
    err = weights(ode.split("let delta =",1)[1].split("ratios =",1)[0])
    require((len(high),len(err))==(5,6),"RK45 weight counts")
    law("Numeric.ODE","constant_rhs_exact_and_embedded_error_zero",
        both(sum(high)*h*x==h*x,sum(err)*h*x==0))
    law("Numeric.Factorization","lu_pivot_elimination",
        implies(a!=0,both(c-(c/a)*a==0,(c/a)*b+(d-(c/a)*b)==d)))
    law("Numeric.Factorization","reorthogonalization_preserves_projection",
        (x-a*u-b*u)+(a+b)*u==x)
    law("Numeric.Factorization","jacobi_similarity_trace",
        (x-t*c)+(y+t*c)==x+y)
    law("Numeric.Fourier","bluestein_phase_and_mirror",
        implies(both(n>=1,n<2**31,0<=i,i<n,0<=j,j<n),
                both((i-j)**2-i*i-j*j == -2*i*j,i*i<2**63,
                     implies(i<j,2*n-1+i-j>=n))))
    law("Numeric.Filter","transposed_biquad_two_delays",
        a*x+(b*y-u*h+(c*t-v*k)) == a*x+b*y+c*t-u*h-v*k)
    law("Data.Tensor","row_major_mixed_radix_step",
        implies(both(m>0,n>0,0<=i,i<m,0<=j,j<n,m*n<2**63),
                both(i*n+j>=0,i*n+j<m*n,i*n+j<2**63)))
    law("Numeric.Regression","augmented_ridge_norm_identity",
        (a*x+b*y-d)**2+(t*x)**2+(t*y)**2 == (a*x+b*y-d)**2+t*t*(x*x+y*y))
    law("Math.Geometry","orientation_invariant_under_translation",
        ((u+x)-(a+x))*((h+y)-(b+y))-((v+y)-(b+y))*((k+x)-(a+x)) ==
        (u-a)*(h-b)-(v-b)*(k-a))
    law("Math.Special","lower_gamma_series_rescaling",
        implies(both(a>0,k>0),(t*x/(a+k))*(a+k)==t*x))

    # Real Schur: exact, local algebra for the rotation, QR seed, and
    # the terminal conjugate block. No assumption of QR convergence.
    law("Numeric.Schur", "plane_rotation_inverse",
        both(a*(a*x+b*y)-b*(a*y-b*x) == (a*a+b*b)*x,
             b*(a*x+b*y)+a*(a*y-b*x) == (a*a+b*b)*y))
    law("Numeric.Schur", "similarity_preserves_trace",
        (a*x+b*y)*x+(c*x+d*y)*y+(b*x-a*y)*(-y)+(d*x-c*y)*x == (a+d)*(x*x+y*y))
    law("Numeric.Schur", "double_shift_seed",
        both((u-a)*(u-d)+v*y-b*c == u*u+v*y-(a+d)*u+(a*d-b*c),
             y*(u+x-a-d) == y*u+x*y-(a+d)*y))
    law("Numeric.Schur", "equal_diagonal_complex_pair",
        implies(both(b*c < 0, t*t == -b*c), (x-a)**2-b*c == (x-a)**2+t*t))
    law("Numeric.Schur", "adjacent_rotation_workspace_bounds",
        implies(both(n > 0, n*n < 2**59, i >= 0, i+1 < n, j >= 0, j < 2*n),
                both(j*n+i >= 0, j*n+i+1 < 2*n*n, (j*n+i+1)*8 < 2**63)))
    # LDL^T: lower-column update and elimination of one pivot. The
    # stack's low end and unconsumed suffix meet only at full occupancy.
    law("Numeric.Sparse", "ldl_schur_complement",
        implies(both(d > 0, d*t == y),
                d*(x+t*u)**2+(a-y*t)*u*u == d*x*x+2*y*x*u+a*u*u))
    law("Numeric.Sparse", "ldl_forward_and_reverse_substitution",
        implies(both(d > 0, a > 0, x == d*(u+t*v), y == t*x+a*v),
                both((y-t*x)/a == v, x/d-t*v == u)))
    law("Numeric.Sparse", "ldl_postorder_stack_disjoint",
        implies(both(0 < i, i <= j, j <= n), both(i-1 <= j-1, 0 <= i-1, j-1 < n)))
    law("Numeric.Sparse", "ldl_symbolic_budget",
        implies(both(n >= 0, i >= 0, j >= 0, j <= n-i, j <= (2**63-1)//8-i),
                both(i+j <= n, 8*(i+j) < 2**63)))
    law("Numeric.Sparse", "jacobi_direction_recursion",
        implies(both(d > 0, d*u == y), d*(u+t*x) == y+t*d*x))
    law("Numeric.Sparse", "bicgstab_two_residual_updates",
        implies(both(y == b-a*x, u == y-t*a*c), u-k*a*u == b-a*(x+t*c+k*u)))
    law("Numeric.Sparse", "bicgstab_minimal_residual_projection",
        implies(both(u*u+v*v > 0, t*(u*u+v*v) == x*u+y*v),
                (x-t*u)*u+(y-t*v)*v == 0))

    # A full three-diagonal CSR pattern has 3*n-2 slots and each
    # interior row is contiguous. The last pivot is at slot 3*n-3.
    law("Numeric.Sparse", "three_diagonal_csr_offsets",
        implies(both(n >= 2, n < (2**63-1)//3, i >= 0, i+1 < n),
                both(3*i+1 >= 0, 3*i+2 < 3*n-2, 3*i+3 < 3*n-2, 3*n < 2**63)))
    law("Numeric.Sparse", "tridiagonal_positive_pivot",
        implies(both(d > 0, d*a > y*y), a-y/d*y > 0))
    law("Numeric.Schur", "transposed_basis_update",
        both(x*(a*u+b*v)+y*(c*u+d*v) == u*(a*x+c*y)+v*(b*x+d*y),
             (a*u+b*v)**2+(b*u-a*v)**2 == (a*a+b*b)*(u*u+v*v)))
    law("Numeric.Schur", "bulge_column_cutoff",
        implies(both(i >= 0, i+2 <= n, j >= i+4), both(j > i+1, j > (i+2)+1)))
