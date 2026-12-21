"""Real identities, propagated rounding envelopes and integer format invariants."""
from fractions import Fraction
from pathlib import Path
import re
import z3 as z
from proof import require

LIB = Path(__file__).resolve().parents[2]/"lib"


def read(module):
    return (LIB/(module.replace(".","/")+".hs")).read_text(encoding="utf-8")


def run_all(ledger):
    def law(module,name,theorem,detail,kind="unbounded"):
        ledger.prove_valid(module,"algorithm_"+name,theorem,logic=None,kind=kind,detail=detail)

    def mutant(module,name,predicate):
        ledger.prove_sat(module,"algorithm_mutant_"+name,predicate,logic=None,
                         detail="A deliberately changed algorithm violates its bound or format.")

    both,when=z.And,z.Implies
    def absval(x):
        return z.If(x<0,-x,x)
    x,y,s,c,a,b,e,f,r,t=z.Reals("ac_x ac_y ac_s ac_c ac_a ac_b ac_e ac_f ac_r ac_t")
    n=z.Real("ac_n")
    # q represents exp(-abs(z)). Stable sigmoid branches have the same
    # denominator, and the negative branch retains small positive tails.
    law("AI.Binary","sigmoid_complement",when(both(x>0,x<=1),
        both(x/(1+x)+1/(1+x)==1, x/(1+x)>0, x/(1+x)<=z.RealVal(1)/2)),
        "Exact real arithmetic before rounding. The positive-label derivative is -sigmoid(-z).")
    law("Numeric.Stable","logaddexp_scale",when(both(x>0,y>0,x>=y),
        both(y/x<=1, x*(1+y/x)==x+y)), "x and y are positive exponentials. Factor out the larger.")
    count,trim=z.Ints("trim_count trim_each")
    law("Statistics.Sample","trim_extent",when(both(count>0,count<2**63,0<=trim,trim<count-trim),
        both(0<count-trim-trim,count-trim-trim<=count,2*trim<2**63)),
        "Positive remaining count and representable intermediate extents.")
    left,right=z.Ints("pcm_left pcm_right")
    law("Audio.Signal","downmix",when(both(-32768<=left,left<=32767,-32768<=right,right<=32767),
        both(-65536<=left+right,left+right<=65534)),
        "Stereo sum fits i64 and division by two is exact in binary64, before ties-to-even rounding.")
    # Here x and y are ideal values. a and b are signed input errors,
    # r is the signed local residual, bounded using the adjacent midpoint.
    inputs=both(absval(a)<=e,absval(b)<=f,absval(r)<=t)
    law("Numeric.Stable","sum_envelope",when(inputs,absval(a+b+r)<=e+f+t),
        "Triangle inequality for a rounded addition, including underflow.", "inductive")
    law("Numeric.Stable","product_envelope",
        when(inputs,absval((x+a)*(y+b)+r-x*y)<=absval(x)*f+absval(y)*e+e*f+t),
        "Multiply two enclosures and account for one rounding.", "inductive")
    law("Numeric.Stable","division_by_exact_count",
        when(both(inputs,n>=1),absval((x+a)+n*r-x)<=e+n*t),
        "Positive exact count n. Clear the denominator in the forward bound.", "inductive")
    law("Numeric.Stable","nearest_adjacent_spacing",
        when(both(t>0,absval(r)<=t/2,z.Or(t<=absval(x)/2**52,
                                         t==z.RealVal(1)/(2**1074))),
             absval(r)<=absval(x)/2**53+z.RealVal(1)/(2**1075)),
        "Adjacent-bin spacing or subnormal spacing, nearest rounding without overflow.")
    law("Numeric.Stable","compensation_step",
        when(both(absval(s+c-x)<=e,absval(b)<=f,absval(r)<=t,s+(y+b)==a+n),
             absval(a+(c+n+r)-(x+y))<=e+f+t),
        "Given exact recovered low n, only the correction accumulator adds a new residual.","inductive")
    mutant("Numeric.Stable","lost_product_cross_term",
           both(x==0,y==0,e==1,f==1,a==e,b==f,absval((x+a)*(y+b))>absval(x)*f+absval(y)*e))

    text=read("Numeric.Stable")
    require("abs x > 0.5" in text and "go 18 1.0" in text and "(x / fromIntegral i)*a" in text,
            "review expm1 domain and coefficients")
    horner=z.RealVal(1)
    polynomial=factorial=1
    total=z.RealVal(0)
    for i in range(1,19):
        polynomial*=x
        factorial*=i
        total+=polynomial/factorial
        if i<18:
            horner=1+(x/(19-i))*horner
    law("Numeric.Stable","expm1_horner",
        z.simplify(horner*x==total,som=True),"Degree 18 exact real polynomial before roundoff.")
    law("Numeric.Stable","expm1_abs_tail",
        when(both(absval(x)<=z.RealVal(1)/2,n>=19,t>=0),
             both(40*absval(x)<=n+1,t+z.RealVal(40)/39*(t/40)<=z.RealVal(40)/39*t)),
        "After degree 18 the next absolute term is at most 1/40 of its predecessor.","inductive")

    table=re.findall(r"= (0\.\d+)\*pair (0\.\d+)",read("Numeric.Quadrature"))
    require(len(table)==4,"missing gauss8 table")
    nodes=[(Fraction(float(w)),Fraction(float(v))) for w,v in table]
    require(all(w>0 and 0<v<1 for w,v in nodes),"invalid node domain")
    # Universal over coefficient vectors, for the actual nearest-double
    # weights and nodes interpreted exactly. Native rounding is separate.
    coefficients=z.Reals(" ".join("ac_c"+str(i) for i in range(16)))
    errors=[]
    for k in range(16):
        moment=sum(w*(v**k+(-v)**k) for w,v in nodes)
        exact=Fraction(0 if k%2 else 2,k+1)
        errors.append(z.Q((moment-exact).numerator,(moment-exact).denominator))
    law("Numeric.Quadrature","gauss8_table_moments",
        absval(sum(ei*ci for ei,ci in zip(errors,coefficients)))*2**51<=sum(map(absval,coefficients)),
        "On [-1,1] all real polynomials of degree <=15. Table error only, before expression rounding.")
    mutant("Numeric.Quadrature","missing_symmetric_node",
           both(x==1,absval(z.Q(nodes[0][0].numerator,nodes[0][0].denominator)*x)>1/z.RealVal(2**51)))

    require("q = ss-delta*(delta/fromIntegral n)" in read("Statistics.Sample"),
            "review sample variance recentering")
    law("Statistics.Sample","pivot_independent_variance",
        z.simplify(n*(s-2*c*x+n*c*c)-(x-n*c)**2==n*s-x*x,som=True),
        "s=sum of squares, x=sum, c an arbitrary pivot including a rounded mean.")
    law("Statistics.Sample","pairwise_variance",
        z.simplify((n+1)*(s+y*y)-(x+y)**2==n*s-x*x+(s-2*x*y+n*y*y),som=True),
        "Add one observation to the sum over squared pair differences.","inductive")
    law("Statistics.Sample","cross_moment",
        z.simplify(n*(s-a*y-b*x+n*a*b)-(x-n*a)*(y-n*b)==n*s-x*y,som=True),
        "Two arbitrary pivots cancel in the corrected covariance numerator.")
    mutant("Statistics.Sample","omit_mean_correction",
           both(n==2,x==2,s==2,c==0,n*(s-2*c*x+n*c*c)!=n*s-x*x))

    i,j,w,h,k,u,v=z.Ints("ac_i ac_j ac_w ac_h ac_k ac_u ac_v")
    max64=2**63-1
    require("n > 4294967259" in read("Media.Wave") and "n+36" in read("Media.Wave"),
            "review WAVE size guard")
    law("Media.Wave","riff_lengths",when(both(i>=0,i<=4294967259,j>=1,z.Or(k==1,k==2),
        j*2*k<=2**32-1),both(i+36<2**32,i+44<2**63,j*2*k<2**32,2*k<2**16)),
        "PCM payload i, sample rate j, k channels. Size fields precede the actual buffer by eight bytes.")
    law("Media.Wave","sample_round_trip",when(both(i>=-32768,i<=32767),
        z.If(i%65536<32768,i%65536,i%65536-65536)==i),"Signed PCM16 little-endian representation.")
    law("Audio.Signal","interleaved_offset",
        when(both(i>=0,i<h,j>=0,j<k,z.Or(k==1,k==2),2*h*k<=max64),
             both(2*(i*k+j)>=0,2*(i*k+j)+1<2*h*k,2*(i*k+j)+1<max64)),
        "Both sample bytes are in bounds without signed index overflow.")
    law("Audio.Signal","resample_arithmetic",
        when(both(i>=0,k>0,w>0,h>=0,h*w<=max64,(i+1)*k<=h*w),
             both(i*k>=0,i*k<=max64,i*k<h*w)),
        "Output frame i, input rate k and output rate w. The product used for source lookup fits i64.")
    law("Audio.Signal","linear_interpolation_range",
        when(both(-32768<=a,a<=32767,-32768<=b,b<=32767,0<=t,t<1),
             both(-32768<=a+(b-a)*t,a+(b-a)*t<=32767)),
        "Convex combination in exact arithmetic, before nearest-even PCM quantization.")

    pitch=((3*w+3)/4)*4
    law("Media.Bitmap","stride_and_pixels",
        when(both(1<=w,w<=2**31-1,0<=i,i<w),both(3*w<=pitch,pitch<=4*w,
             pitch%4==0,0<=pitch-3*w,pitch-3*w<=3,3*i+2<pitch)),
        "24-bit pixels fit in aligned rows, with at most three pad bytes.")
    law("Media.Bitmap","image_length",
        when(both(w>0,h>0,k<=4*w,k>=3*w,4*w*h<=max64,h*k<=4294967241,0<=j,j<h),
             both((j+1)*k+54<=2**32-1,h*k<=max64)),"Safe bottom-up addressing and BMP length.")
    mutant("Media.Bitmap","omit_row_padding",both(w>0,w<=32,(3*w)%4!=0))
    frame=read("Media.Video")
    triples=re.findall(r"128 \((112\*[rb][-+]\d+\*[rg][-+]\d+\*[bg])\)",frame)
    require("66*r+129*g+25*b" in frame and triples==["112*b-38*r-74*g","112*r-94*g-18*b"],
            "review YUV coefficients")
    rgb=both(0<=i,i<=255,0<=u,u<=255,0<=v,v<=255)
    for label,base,dot,lo,hi in (("luma",16,66*i+129*u+25*v,16,235),
                               ("cb",128,112*v-38*i-74*u,16,240),
                               ("cr",128,112*i-94*u-18*v,16,240)):
        channel=base+(dot+128)/256
        law("Media.Video",label+"_range_and_error",when(rgb,both(lo<=channel,channel<=hi,
              -128<=256*(channel-base)-dot,256*(channel-base)-dot<=128)),
            "All RGB8 inputs. Quantization error <= 1/2 with respect to stored integer coefficients.")
    law("Media.Video","plane_positions",when(both(h>0,4*h<=max64,0<=i,i<h),
        both(6+i<6+h,6+h+i<6+2*h,6+2*h+i<6+3*h,6+3*h<=max64)),
        "All three planes are separate and addressable after the frame marker.")
    blocks=(h+65534)/65535
    payload=6+h+5*blocks
    chunks=(payload+16777215)/16777216
    law("Media.PNG","stored_stream_and_idat_size",
        when(both(h>0,h<=max64//2),
             both(blocks>0,chunks>0,payload>=h,payload+12*chunks+45<=max64)),
        "Exact stored DEFLATE, zlib and IDAT overhead after the scanline guard.")
