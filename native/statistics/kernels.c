/* Optional, region-backed binary64 columns for Statistics.Batch. Compile
   without fast-math. No global state, hidden workspace or heap allocation. */
#include <stdint.h>
#include <stddef.h>
#if defined(__clang__)
#pragma clang fp contract(off)
#endif
#if defined(__AVX2__)
#include <immintrin.h>
#endif

typedef int64_t I;

static double real(I bits) {
    double x;
    __builtin_memcpy(&x, &bits, sizeof x);
    return x;
}

static inline double larger(double x, double y) { return x > y ? x : y; }

/* Inspect the binary64 exponent without a floating-point comparison. */
static inline int finite_value(double x) {
    uint64_t bits;
    __builtin_memcpy(&bits, &x, 8);
    return ((bits >> 52) & 2047) != 2047;
}

/* Equal-width right-closed bins, including the lowest endpoint. The
   caller reserves bins+1 counters. Cell zero handles x==lo separately. */
I fhs_stats_hist(I xp, I n, I lp, I hp, I bins, I outp) {
    const double *x = (const double *)xp;
    I *out = (I *)outp;
    double lo = real(lp), hi = real(hp);
    if (!xp || !outp || n<0 || n>INT64_MAX/8 || bins<1 || bins>INT64_MAX/8 ||
        !(hi>lo) || !__builtin_isfinite(hi-lo)) return 0;
    double step = (hi-lo)/bins;
    double prev = lo;
    for (I i=0; i<bins; ++i) {
        double next = i+1 == bins ? hi : lo+(i+1)*step;
        if (!(next>prev)) return 0;
        prev = next;
        out[i+1] = 0;
    }
    out[0] = 0;
    I i = 0;
#if defined(__AVX2__)
    /* Round to the closest break then compare the original input with
       that break. This also handles values one ulp either side of a knot.
       Only use the reciprocal when its rounding error is well below half
       a cell and the reconstructed last break is exact. */
    if (bins<=16777216 && step>=__DBL_MIN__ && 1/step>=__DBL_MIN__ && lo+bins*step==hi) {
        __m256d bias = _mm256_set1_pd(6755399441055744.);
        __m256d low = _mm256_set1_pd(lo), high = _mm256_set1_pd(hi);
        __m256d scale = _mm256_set1_pd(1/step);
        uint64_t bits;
        __builtin_memcpy(&bits,&step,8);
        /* An aligned power-of-two grid admits exact scaling to integer
           break coordinates. Shift the bias by the integral lower bound. */
        double offset = lo/step;
        if ((bits & UINT64_C(0xfffffffffffff))==0 && step<=1 &&
            __builtin_fabs(offset)<0x1p40 && (I)offset==offset) {
            __m256d shift = _mm256_set1_pd(6755399441055744.-offset);
            __m256i correction = _mm256_castpd_si256(bias);
            for (; i+4<=n; i+=4) {
                __m256d a = _mm256_loadu_pd(x+i);
                __m256d bad = _mm256_or_pd(_mm256_cmp_pd(low,a,_CMP_NLE_US),
                                            _mm256_cmp_pd(a,high,_CMP_NLE_US));
                if (_mm256_movemask_pd(bad)) return 0;
                __m256d pos = a*scale;
                __m256d r = pos+shift;
                __m256i more = _mm256_castpd_si256(_mm256_cmp_pd(r-shift,pos,_CMP_LT_OS));
                __m256i idx = _mm256_sub_epi64(_mm256_castpd_si256(r),correction);
                idx = _mm256_sub_epi64(idx,more);
                ++out[idx[0]];
                ++out[idx[1]];
                ++out[idx[2]];
                ++out[idx[3]];
            }
        }
        for (; i+4<=n; i+=4) {
            __m256d a = _mm256_loadu_pd(x+i);
            __m256d bad = _mm256_or_pd(_mm256_cmp_pd(low,a,_CMP_NLE_US),
                                        _mm256_cmp_pd(a,high,_CMP_NLE_US));
            __m256d rounded = (a-low)*scale+bias;
            __m256d edge = low+(rounded-bias)*_mm256_set1_pd(step);
            __m256i more = _mm256_castpd_si256(_mm256_cmp_pd(edge,a,_CMP_LT_OS));
            __m256i idx = _mm256_sub_epi64(_mm256_castpd_si256(rounded),more);
            /* Even foreign code changing FP rounding cannot address a
               counter outside the caller's allocation. */
            bad = _mm256_or_pd(bad,_mm256_cmp_pd(_mm256_castsi256_pd(idx),
                  _mm256_set1_pd(6755399441055744.+bins),_CMP_NLE_US));
            if (_mm256_movemask_pd(bad)) return 0;
            idx = _mm256_sub_epi64(idx,_mm256_castpd_si256(bias));
            ++out[idx[0]];
            ++out[idx[1]];
            ++out[idx[2]];
            ++out[idx[3]];
        }
    }
#endif
    for (; i<n; ++i) {
        double a = x[i];
        if (!(a>=lo && a<=hi)) return 0;
        I j = (I)((a-lo)/step);
        if (j>=bins) j=bins-1;
        if (j>0 && a<=lo+j*step) --j;
        else if (j+1<bins && a>lo+(j+1)*step) ++j;
        ++out[j+1];
    }
    out[1] += out[0];
    return 1;
}

static double add(double a, double b, double *error) {
    double s = a+b;
    *error += __builtin_fabs(a) >= __builtin_fabs(b) ? (a-s)+b : (b-s)+a;
    return s;
}

#if defined(__AVX2__)
typedef __m256d V;
#define load _mm256_loadu_pd
#define put _mm256_storeu_pd
#define splat _mm256_set1_pd
#define zero _mm256_setzero_pd
static __attribute__((noinline)) double combine(double x, double y) { return x+y; }
static inline double horizontal(V x) {
    __m128d y = _mm_add_pd(_mm256_castpd256_pd128(x), _mm256_extractf128_pd(x,1));
    return combine(_mm_cvtsd_f64(y),_mm_cvtsd_f64(_mm_unpackhi_pd(y,y)));
}
#endif

/* Three-way selection in private scratch. The iteration cap makes a bad
   pivot sequence fall back to the library sort, never an approximate median. */
static int select_at(double *p, I n, I k, double *value) {
    I lo = 0, hi = n;
    for (int pass=0; pass<96; ++pass) {
        double a = p[lo], b = p[lo+(hi-lo)/2], c = p[hi-1];
        double pivot = a<b ? (b<c ? b : (a<c ? c : a)) : (a<c ? a : (b<c ? c : b));
        I left = lo, right = hi, j = lo;
        while (j<right) {
            double x = p[j];
            if (x<pivot) { p[j++] = p[left]; p[left++] = x; }
            else if (x>pivot) { p[j] = p[--right]; p[right] = x; }
            else ++j;
        }
        if (k<left) hi = left;
        else if (k>=right) lo = right;
        else { *value = pivot; return 1; }
    }
    return 0;
}

#if defined(__AVX2__)
/* Permute the selected binary64 lanes to the left. Each selected lane
   comprises two consecutive 32-bit elements. */
static const int32_t compress[16][8] = {
    {0,1,0,1,0,1,0,1},
    {0,1,0,1,0,1,0,1},
    {2,3,0,1,0,1,0,1},
    {0,1,2,3,0,1,0,1},
    {4,5,0,1,0,1,0,1},
    {0,1,4,5,0,1,0,1},
    {2,3,4,5,0,1,0,1},
    {0,1,2,3,4,5,0,1},
    {6,7,0,1,0,1,0,1},
    {0,1,6,7,0,1,0,1},
    {2,3,6,7,0,1,0,1},
    {0,1,2,3,6,7,0,1},
    {4,5,6,7,0,1,0,1},
    {0,1,4,5,6,7,0,1},
    {2,3,4,5,6,7,0,1},
    {0,1,2,3,4,5,6,7}
};
#endif

I fhs_stats_median(I xp, I n, I tmp, I outp) {
    if (!xp || !tmp || !outp || n<1 || n>INT64_MAX/8) return 0;
    const double *x = (const double *)xp;
    double *buf = (double *)tmp;
    I k = (n-1)/2, j = n/2, count = 0, below = 0, i = 0;
    /* An evenly spaced sample proposes a bracket. Count both sides on the
       full input before trusting the bracket, even on ordered or tied data. */
    double lo = -__DBL_MAX__, hi = __DBL_MAX__;
    if (n>=4096) {
        for (I t=0; t<1023; ++t) {
            buf[t] = x[(n/1024)*(t+1)];
            if (!__builtin_isfinite(buf[t])) return 0;
        }
        if (!select_at(buf,1023,483,&lo) || !select_at(buf,1023,539,&hi)) return 0;
    }
#if defined(__AVX2__)
    V invalid = zero();
    __m256i less = _mm256_setzero_si256();
    for (; i+4<=n; i+=4) {
        V a = load(x+i);
        V l = _mm256_cmp_pd(a,splat(lo),_CMP_LT_OS);
        V h = _mm256_cmp_pd(splat(hi),a,_CMP_LT_OS);
        V abs_a = _mm256_andnot_pd(splat(-0.),a);
        invalid = _mm256_or_pd(invalid,_mm256_cmp_pd(abs_a,splat(__DBL_MAX__),_CMP_NLE_US));
        less = _mm256_sub_epi64(less,_mm256_castpd_si256(l));
        unsigned keep = 15u ^ (unsigned)_mm256_movemask_pd(_mm256_or_pd(l,h));
        __m256i order = _mm256_loadu_si256((const __m256i *)compress[keep]);
        __m256i v = _mm256_permutevar8x32_epi32(_mm256_castpd_si256(a),order);
        put(buf+count,_mm256_castsi256_pd(v));
        count += __builtin_popcount(keep);
    }
    if (_mm256_movemask_pd(invalid)) return 0;
    below = less[0]+less[1]+less[2]+less[3];
#endif
    for (; i<n; ++i) {
        if (!__builtin_isfinite(x[i])) return 0;
        if (x[i]<lo) ++below;
        else if (x[i]<=hi) buf[count++] = x[i];
    }
    if (below>k || below+count<=j) {
        __builtin_memcpy(buf,x,(size_t)n*sizeof(double));
        count=n; below=0;
    }
    double a, b;
    if (!select_at(buf,count,k-below,&a)) return 0;
    if (k==j) b=a;
    else if (!select_at(buf,count,j-below,&b)) return 0;
    *(double *)outp = a==b ? a : (a<0 && b>0 ? (a+b)/2 : a+(b-a)/2);
    return 1;
}

static double average(const double *x, I n) {
    double s = 0, e = 0, magnitude = 0;
    for (I i = 0; i < n;) {
        I end = n-i < 1024 ? n : i+1024;
        double v = 0;
#if defined(__AVX2__)
        V a = zero(), b = zero(), c = zero(), d = zero(), mx = zero();
        V mask = splat(-0.);
        for (; i+16 <= end; i+=16) {
            V u = load(x+i), t = load(x+i+4), w = load(x+i+8), z = load(x+i+12);
            a += u; b += t; c += w; d += z;
            V p = _mm256_max_pd(_mm256_andnot_pd(mask,u), _mm256_andnot_pd(mask,t));
            V q = _mm256_max_pd(_mm256_andnot_pd(mask,w), _mm256_andnot_pd(mask,z));
            mx = _mm256_max_pd(mx, _mm256_max_pd(p,q));
        }
        v = horizontal((a+b)+(c+d));
        magnitude = larger(magnitude, horizontal(mx));
#endif
        for (; i < end; ++i) {
            v += x[i];
            magnitude = larger(magnitude, __builtin_fabs(x[i]));
        }
        s = add(s, v, &e);
    }
    /* Sum of magnitudes <= n*max. Retry severe cancellation in input
       order with a correction; rescale before the sum on overflow. */
    if (!__builtin_isfinite(s+e) || __builtin_fabs(s+e) < 1e-6*n*magnitude) {
        double scale = __builtin_isfinite(s+e) ? 1 : 1./n;
        s = e = 0;
        for (I i=0; i<n; ++i) s = add(s, x[i]*scale, &e);
        return scale == 1 ? (s+e)/n : s+e;
    }
    return (s+e)/n;
}

#if defined(__FMA__) && defined(__AVX2__)
/* Only use uncentered sums on well-conditioned inputs. Bound each inner
   accumulation to 32 terms. Overflow, near-zero totals or cancellation in
   the variance/covariance trigger the centered calculation below. */
static inline int moments(const double *x, const double *y, I n, double *out) {
    double a=0, b=0, xx=0, yy=0, xy=0;
    double ea=0, eb=0, ex=0, ey=0, ec=0;
    for (I i=0; i<n;) {
        I end = i+512 < n ? i+512 : n;
        V sx[4]={0}, sy[4]={0}, tx[4]={0}, ty[4]={0}, tc[4]={0};
        for (; i+16<=end; i+=16) {
#pragma unroll
            for (int j=0; j<4; ++j) {
                V u = load(x+i+4*j);
                sx[j] += u;
                tx[j] = _mm256_fmadd_pd(u,u,tx[j]);
                if (y) {
                    V v = load(y+i+4*j);
                    sy[j] += v;
                    ty[j] = _mm256_fmadd_pd(v,v,ty[j]);
                    tc[j] = _mm256_fmadd_pd(u,v,tc[j]);
                }
            }
        }
#define FOLD(z) horizontal(((z)[0]+(z)[1])+((z)[2]+(z)[3]))
        double u=FOLD(sx), v=FOLD(sy), p=FOLD(tx), q=FOLD(ty), r=FOLD(tc);
#undef FOLD
        for (; i<end; ++i) {
            u += x[i]; p += x[i]*x[i];
            if (y) { v += y[i]; q += y[i]*y[i]; r += x[i]*y[i]; }
        }
        a=add(a,u,&ea); xx=add(xx,p,&ex);
        if (y) { b=add(b,v,&eb); yy=add(yy,q,&ey); xy=add(xy,r,&ec); }
    }
    a=(a+ea)/n; b=(b+eb)/n;
    xx+=ex; yy+=ey; xy+=ec;
    double vx=xx-a*a*n, vy=yy-b*b*n, cov=xy-a*b*n;
    if (!__builtin_isfinite(vx) || !(vx>=.25*xx) || !(a*a*n>1e-10*xx)) return 0;
    if (y && (!__builtin_isfinite(vy) || !__builtin_isfinite(cov) || !(vy>=.25*yy) ||
              !(b*b*n>1e-10*yy) || !(cov*cov>1e-8*xx*yy))) return 0;
    out[0]=a; out[1]=b; out[2]=vx/(n-1); out[3]=vy/(n-1); out[4]=cov/(n-1);
    return 1;
}
#endif

/* Result: means, unbiased variances, unbiased covariance. The residual
   first moments correct an inexact representable mean, e.g. 1e16 and 1e16+2. */
I fhs_stats_reduce(I xp, I yp, I n, I outp) {
    if (!xp || !outp || n < 2 || n > INT64_MAX/8) return 0;
    const double *x = (const double *)xp, *y = (const double *)yp;
    double *out = (double *)outp;
#if defined(__FMA__) && defined(__AVX2__)
    if (n >= 256 && (y ? moments(x,y,n,out) : moments(x,NULL,n,out))) return 1;
#endif
    double a = average(x,n), b = y ? average(y,n) : 0;
    if (!finite_value(a) || !finite_value(b)) return 0;
    double xx = 0, yy = 0, xy = 0, dx = 0, dy = 0;
    double ex = 0, ey = 0, ec = 0;
    for (I i=0; i<n;) {
        I end = n-i < 512 ? n : i+512;
        double u = 0, v = 0, c = 0;
#if defined(__AVX2__)
        V sx = zero(), sy = zero(), tx = zero(), ty = zero(), tc = zero();
        V sx2 = zero(), sy2 = zero(), tx2 = zero(), ty2 = zero(), tc2 = zero();
        for (; i+8 <= end; i+=8) {
            V p = load(x+i)-splat(a), p2 = load(x+i+4)-splat(a);
            sx += p; sx2 += p2; tx += p*p; tx2 += p2*p2;
            if (y) {
                V q = load(y+i)-splat(b), q2 = load(y+i+4)-splat(b);
                sy += q; sy2 += q2; ty += q*q; ty2 += q2*q2;
                tc += p*q; tc2 += p2*q2;
            }
        }
        dx += horizontal(sx+sx2);
        u = horizontal(tx+tx2);
        if (y) {
            dy += horizontal(sy+sy2);
            v = horizontal(ty+ty2);
            c = horizontal(tc+tc2);
        }
#endif
        for (; i<end; ++i) {
            double p = x[i]-a;
            dx += p; u += p*p;
            if (y) {
                double q = y[i]-b;
                dy += q; v += q*q; c += p*q;
            }
        }
        xx = add(xx,u,&ex);
        yy = add(yy,v,&ey);
        xy = add(xy,c,&ec);
    }
    xx = ((xx+ex)-dx*(dx/n))/(n-1);
    yy = ((yy+ey)-dy*(dy/n))/(n-1);
    xy = ((xy+ec)-dx*(dy/n))/(n-1);
    if (!finite_value(xx) || !finite_value(yy) || !finite_value(xy) || xx<0 || yy<0) return 0;
    out[0]=a; out[1]=b; out[2]=xx; out[3]=yy; out[4]=xy;
    return 1;
}

#if defined(__AVX2__)
/* Chebyshev interpolation, rounded to nearest binary64 coefficients:
   mpmath (55 digits) chebyfit(exp, [-log(2)/2,log(2)/2], 12).
   Only called for arguments in [-32,0]; the exponent fits in 6 bits. */
static inline V small_exp(V x) {
    /* Add and remove 1.5*2^52 under the default nearest-even rounding. */
    V bias = splat(6755399441055744.);
    V packed = x*splat(1.4426950408889634)+bias;
    V k = packed-bias;
    V r = (x-k*splat(0.69314718036912381649))-k*splat(1.9082149292705877e-10);
    V r2 = r*r, r4 = r2*r2;
    V c0 = splat(1)+r;
    V c1 = splat(0.5000000000000019)+r*splat(0.1666666666666668);
    V c2 = splat(0.0416666666664881)+r*splat(0.008333333333319601);
    V c3 = splat(0.0013888888952314775)+r*splat(0.00019841269890047113);
    V c4 = splat(2.4801485482328494e-05)+r*splat(2.755724091857897e-06);
    V c5 = splat(2.763263963904103e-07)+r*splat(2.5110037605963777e-08);
    V poly = (c0+r2*c1)+r4*((c2+r2*c3)+r4*(c4+r2*c5));
    __m256i exponent = _mm256_add_epi64(_mm256_castpd_si256(packed),_mm256_set1_epi64x(1023));
    return poly*_mm256_castsi256_pd(_mm256_slli_epi64(exponent,52));
}

/* For 0 <= x <= 8, u=(x-2)/(x+4) lies in [-.5,.5]. Interpolate
   exp(x^2/2)*erfc(x/sqrt(2))/2 in u, using 20 Chebyshev nodes.
   Multiplying by exp(-x^2/2) retains relative accuracy in the small tail. */
static inline V scaled_tail(V x) {
    V r = (x-splat(2))/(x+splat(4)), r2 = r*r, r4 = r2*r2;
    V a = splat(0.1681020012231706)+r*splat(-0.3764296677305488);
    V b = splat(0.3908283479032296)+r*splat(-0.2900375866944649);
    V c = splat(0.14192281848592142)+r*splat(-0.03255189218958195);
    V d = splat(-0.007656671226638456)+r*splat(0.006432015344192007);
    V e = splat(0.00044462720378729814)+r*splat(-0.001181933460200818);
    V f = splat(-0.0001071288935996896)+r*splat(0.00023667185550157882);
    V g = splat(5.462504657784449e-05)+r*splat(-4.455332556321467e-05);
    V h = splat(-2.3109268021995465e-05)+r*splat(5.002931964758274e-06);
    V j = splat(7.383040230066784e-06)+r*splat(1.0309319356595541e-06);
    V k = splat(-1.4537267164536163e-06)+r*splat(-6.299128546928697e-07);
    return (a+r2*b)+r4*((c+r2*d)+r4*((e+r2*f)+r4*((g+r2*h)+r4*(j+r2*k))));
}
#endif

/* Return the number of values written. FastHs handles incomplete groups,
   extreme tails and unsupported architectures with its scalar functions. */
I fhs_stats_normal(I xp, I n, I mp, I sp, I mode, I outp) {
#if defined(__AVX2__)
    const double *x = (const double *)xp;
    double *out = (double *)outp;
    double m = real(mp), s = real(sp);
    if (!xp || !outp || n<0 || n>INT64_MAX/8 || !__builtin_isfinite(m) ||
        !__builtin_isfinite(s) || s<=0 || mode<0 || mode>2) return 0;
    double inv = 1/s;
    if (!__builtin_isfinite(inv) || inv<__DBL_MIN__) return 0;
    V factor = splat(0.39894228040143268/s);
    I i = 0;
    while (i+4<=n) {
        V z = (load(x+i)-splat(m))*splat(inv);
        V a = _mm256_andnot_pd(splat(-0.),z);
        if (_mm256_movemask_pd(_mm256_cmp_pd(a,splat(8),_CMP_NLE_US))) break;
        V e = small_exp(splat(-0.5)*a*a);
        if (!mode) put(out+i,e*factor);
        else {
            V q = scaled_tail(a)*e;
            V sign = mode == 1 ? z : zero()-z;
            put(out+i,_mm256_blendv_pd(splat(1)-q,q,sign));
        }
        i+=4;
    }
    return i;
#else
    (void)xp; (void)n; (void)mp; (void)sp; (void)mode; (void)outp;
    return 0;
#endif
}
