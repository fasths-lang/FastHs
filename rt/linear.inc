/* Region-local numerical kernels. Empty results select the portable
   implementation in Numeric.Schur / Numeric.Sparse. No input is mutated.
   Keep CPU detection and the checked, non-vector ABI outside AVX code. */
#ifdef FASTHS_AVX2
#define LIN_INLINE AVX2_FMA static inline __attribute__((always_inline))
#define LIN_ABS(x) __builtin_fabs(x)
typedef int64_t LinIndex;

LIN_INLINE double lin_max(double x, double y) { return x > y ? x : y; }

LIN_INLINE double lin_sum(__m256d x) {
    __m128d t=_mm_add_pd(_mm256_castpd256_pd128(x),_mm256_extractf128_pd(x,1));
    return _mm_cvtsd_f64(_mm_add_sd(t,_mm_unpackhi_pd(t,t)));
}

LIN_INLINE double lin_dot(const double *x, const double *y, LinIndex n) {
    __m256d a=_mm256_setzero_pd(), b=a;
    LinIndex k=0;
    for (;k<=n-8;k+=8) {
        a=_mm256_fmadd_pd(_mm256_loadu_pd(x+k),_mm256_loadu_pd(y+k),a);
        b=_mm256_fmadd_pd(_mm256_loadu_pd(x+k+4),_mm256_loadu_pd(y+k+4),b);
    }
    if (k<=n-4) {
        a=_mm256_fmadd_pd(_mm256_loadu_pd(x+k),_mm256_loadu_pd(y+k),a);
        k+=4;
    }
    double sum=lin_sum(_mm256_add_pd(a,b));
    for (;k<n;++k) sum+=x[k]*y[k];
    return sum;
}

/* The two ranges are disjoint. The tail touches only actual elements. */
LIN_INLINE void lin_sub(double *restrict y, const double *restrict x, double scale, LinIndex n) {
    __m256d f=_mm256_set1_pd(scale);
    LinIndex k=0;
    for (;k<=n-4;k+=4)
        _mm256_storeu_pd(y+k,_mm256_fnmadd_pd(f,_mm256_loadu_pd(x+k),_mm256_loadu_pd(y+k)));
    for (;k<n;++k) y[k]-=scale*x[k];
}

/* Left multiplication by I - tau*v*v^T, v[0]=1. */
LIN_INLINE void lin_left(double *m, LinIndex stride, LinIndex width,
                         const double *v, LinIndex len, double tau, double *temp) {
    for (LinIndex j=0;j<width;++j) temp[j]=m[j];
    for (LinIndex i=1;i<len;++i) lin_sub(temp,m+i*stride,-v[i],width);
    for (LinIndex i=0;i<len;++i) lin_sub(m+i*stride,temp,tau*v[i],width);
}

/* Orthogonal reduction to Hessenberg form with long reflectors.
   Q is accumulated transposed so both updates use contiguous rows. */
AVX2_FMA static int lin_hessenberg(double *h, double *qt, LinIndex n, double *v, double *temp) {
    for (LinIndex k=0;k<n-2;++k) {
        LinIndex start=k+1, len=n-start;
        double scale=0;
        for (LinIndex i=1;i<len;++i) scale=lin_max(scale,LIN_ABS(h[(start+i)*n+k]));
        if (scale==0) continue;
        scale=lin_max(scale,LIN_ABS(h[start*n+k]));
        for (LinIndex i=0;i<len;++i) v[i]=h[(start+i)*n+k]/scale;
        double norm=jacobi_root(lin_dot(v,v,len));
        if (!(norm>0)) return 0;
        double root=v[0]<0 ? -norm : norm;
        double den=v[0]+root, tau=den/root;
        v[0]=1;
        for (LinIndex i=1;i<len;++i) v[i]/=den;
        h[start*n+k]=-scale*root;
        for (LinIndex i=start+1;i<n;++i) h[i*n+k]=0;
        lin_left(h+start*n+start,n,len,v,len,tau,temp);
        lin_left(qt+start*n,n,n,v,len,tau,temp);
        for (LinIndex i=0;i<n;++i) {
            double *row=h+i*n+start;
            double f=tau*lin_dot(row,v,len);
            lin_sub(row,v,f,len);
        }
    }
    return 1;
}

/* A Francis step needs only a three-row reflector. Fuse the projection
   and update while all three vectors are still in registers. */
LIN_INLINE void lin_reflect(double *a, LinIndex n, LinIndex width, double tau, double u, double v) {
    double *b=a+n, *c=b+n;
    __m256d t=_mm256_set1_pd(tau), p=_mm256_set1_pd(u), q=_mm256_set1_pd(v);
    LinIndex i=0;
    for (;i<=width-4;i+=4) {
        __m256d x=_mm256_loadu_pd(a+i), y=_mm256_loadu_pd(b+i), z=_mm256_loadu_pd(c+i);
        __m256d d=_mm256_mul_pd(t,_mm256_fmadd_pd(q,z,_mm256_fmadd_pd(p,y,x)));
        _mm256_storeu_pd(a+i,_mm256_sub_pd(x,d));
        _mm256_storeu_pd(b+i,_mm256_fnmadd_pd(p,d,y));
        _mm256_storeu_pd(c+i,_mm256_fnmadd_pd(q,d,z));
    }
    for (;i<width;++i) {
        double d=tau*(a[i]+u*b[i]+v*c[i]);
        a[i]-=d; b[i]-=u*d; c[i]-=v*d;
    }
}

/* Terminal 2x2 similarity and final two-row bulge chase. */
AVX2_FMA static void lin_turn(double *h, double *qt, LinIndex n, LinIndex i,
                              LinIndex end, double x, double y) {
    if (y==0) return;
    double scale=lin_max(LIN_ABS(x),LIN_ABS(y));
    x/=scale; y/=scale;
    double norm=jacobi_root(x*x+y*y);
    double c=x/norm, s=y/norm;
    for (LinIndex j=i;j<n;++j) {
        double *p=h+i*n+j, a=p[0], b=p[n];
        p[0]=c*a+s*b; p[n]=c*b-s*a;
    }
    for (LinIndex j=0;j<n;++j) {
        double *p=qt+i*n+j, a=p[0], b=p[n];
        p[0]=c*a+s*b; p[n]=c*b-s*a;
    }
    for (LinIndex j=0;j<end;++j) {
        double *p=h+j*n+i, a=p[0], b=p[1];
        p[0]=c*a+s*b; p[1]=c*b-s*a;
    }
}

LIN_INLINE double lin_hypot(double x, double y) {
    double scale=lin_max(LIN_ABS(x),LIN_ABS(y));
    if (scale==0) return 0;
    x/=scale; y/=scale;
    return scale*jacobi_root(x*x+y*y);
}

AVX2_FMA static void lin_pair(double *h, double *qt, LinIndex n, LinIndex i) {
    double *p=h+i*n+i;
    double a=p[0], b=p[1], c=p[n], d=p[n+1];
    double delta=0.5*a-0.5*d, f=LIN_ABS(delta);
    double g=jacobi_root(LIN_ABS(b))*jacobi_root(LIN_ABS(c));
    int same=(b>=0)==(c>=0);
    if (same || f>=g) {
        double r=same ? lin_hypot(delta,g) :
            (f==0 ? 0 : jacobi_root(f-g)*jacobi_root(f)*jacobi_root(1+g/f));
        lin_turn(h,qt,n,i,i+2,delta<0 ? delta-r : delta+r,c);
        p[n]=0;
    } else if (delta!=0) {
        double k=0.5*b+0.5*c, radius=lin_hypot(k,delta);
        lin_turn(h,qt,n,i,i+2,1,-delta/(k>=0 ? k+radius : k-radius));
        p[0]=p[n+1]=0.5*a+0.5*d;
    }
}

LIN_INLINE int lin_split(const double *p, LinIndex n, double tol) {
    double a=p[0], b=LIN_ABS(p[1]), c=LIN_ABS(p[n]), d=p[n+1];
    if (c==0) return 1;
    if (c>tol*LIN_ABS(a)+tol*LIN_ABS(d)) return 0;
    double ab=lin_max(b,c), ba=b<c ? b : c;
    double f=LIN_ABS(d), g=LIN_ABS(a-d), aa=lin_max(f,g), bb=f<g ? f : g;
    double scale=lin_max(aa,ab);
    return ba*(ab/scale)<=tol*bb*(aa/scale);
}

AVX2_FMA static int lin_sweep(double *h, double *qt, LinIndex n, LinIndex lo,
                               LinIndex hi, LinIndex age) {
    const double *lead=h+lo*n+lo, *tail=h+(hi-1)*n+hi-1;
    double a=tail[0], b=tail[1], c=tail[n], d=tail[n+1];
    double u=lead[0], v=lead[1], y=lead[n], z=lead[n+1], f=lead[2*n+1];
    double scale=lin_max(lin_max(LIN_ABS(a),LIN_ABS(b)),lin_max(LIN_ABS(c),LIN_ABS(d)));
    scale=lin_max(scale,lin_max(lin_max(LIN_ABS(u),LIN_ABS(v)),LIN_ABS(y)));
    scale=lin_max(scale,lin_max(LIN_ABS(z),LIN_ABS(f)));
    if (!(scale>0)) return 0;
    a/=scale; b/=scale; c/=scale; d/=scale; u/=scale; v/=scale; y/=scale; z/=scale; f/=scale;
    if (age && age%10==0) {
        d+=(age%20==0 ? -0.75 : 0.75)*LIN_ABS(c);
        a=d; b=0;
    }
    double x=(u-a)*(u-d)+v*y-b*c;
    double w=y*f;
    y*=u+z-a-d;
    for (LinIndex k=lo;k<hi-1;++k) {
        double *row=h+k*n;
        if (k!=lo) { x=row[k-1]; y=row[n+k-1]; w=row[2*n+k-1]; }
        if (y==0 && w==0) continue;
        double m=lin_max(LIN_ABS(x),lin_max(LIN_ABS(y),LIN_ABS(w)));
        if (!(m>0)) return 0;
        x/=m; y/=m; w/=m;
        double r=jacobi_root(x*x+y*y+w*w);
        if (x<0) r=-r;
        double den=x+r, tau=den/r, p=y/den, q=w/den;
        if (k!=lo) {
            row[k-1]=-r*m;
            row[n+k-1]=row[2*n+k-1]=0;
        }
        lin_reflect(row+k,n,n-k,tau,p,q);
        lin_reflect(qt+k*n,n,n,tau,p,q);
        LinIndex bound=k+3<hi ? k+3 : hi;
        for (LinIndex j=0;j<=bound;++j) {
            double *t=h+j*n+k;
            double e=tau*(t[0]+p*t[1]+q*t[2]);
            t[0]-=e; t[1]-=p*e; t[2]-=q*e;
        }
    }
    double *last=h+(hi-1)*n+hi-2;
    double lhs=last[0], rhs=last[n];
    if (rhs!=0) {
        lin_turn(h,qt,n,hi-1,hi+1,lhs,rhs);
        last[0]=lin_hypot(lhs,rhs);
        last[n]=0;
    }
    return 1;
}

AVX2_FMA static int lin_schur(double *h, LinIndex n, double tol, LinIndex budget) {
    double *qt=h+n*n, *scratch=qt+n*n;
    for (LinIndex i=0;i<n;++i)
        for (LinIndex j=0;j<n;++j) qt[i*n+j]=(i==j);
    if (!lin_hessenberg(h,qt,n,scratch,scratch+n)) return 0;
    LinIndex hi=n-1, age=0;
    while (hi>0) {
        LinIndex lo=hi;
        while (lo>0 && !lin_split(h+(lo-1)*n+lo-1,n,tol)) --lo;
        if (lo) h[lo*n+lo-1]=0;
        if (hi==lo) { --hi; age=0; }
        else if (hi==lo+1) { lin_pair(h,qt,n,lo); hi-=2; age=0; }
        else {
            if (!budget || !lin_sweep(h,qt,n,lo,hi,age)) return 0;
            --budget; ++age;
        }
    }
    for (LinIndex i=0;i<n;++i)
        for (LinIndex j=0;j<i;++j) {
            double t=qt[i*n+j]; qt[i*n+j]=qt[j*n+i]; qt[j*n+i]=t;
        }
    for (LinIndex i=0;i<2*n*n;++i) if (!__builtin_isfinite(h[i])) return 0;
    return 1;
}
#endif

void fast_rt_schur_f64(FastStr *out, int64_t m, int64_t n, int64_t bits,
                       int64_t steps, const char *src, int64_t len) {
    *out=(FastStr){"",0};
#ifdef FASTHS_AVX2
    union {int64_t bits; double x;} eps={.bits=bits};
    if (m!=n || n<3 || n>=INT64_MAX/16 || n>INT64_MAX/16/(n+1) || len!=8*n*n ||
        !(eps.x>0 && eps.x<1) || steps<0 || simd_features()!=3) return;
    double *h=fast_rt_alloc(16*n*(n+1));
    for (int64_t i=0;i<n*n;++i) {
        h[i]=mat_read(src,i);
        if (!__builtin_isfinite(h[i])) return;
    }
    if (lin_schur(h,n,eps.x,steps)) *out=(FastStr){(char *)h,16*n*n};
#endif
}

#ifdef FASTHS_AVX2
/* The library supplies validated CSR. Check the full layout again here
   before indexing a row, including all offsets and the terminal size. */
static int lin_csr(int64_t n, int64_t z, const int64_t *p, const int64_t *q,
                   const double *v) {
    if (p[0]!=0 || p[n]!=z) return 0;
    for (int64_t i=0;i<n;++i) {
        if (p[i+1]<p[i] || p[i+1]>z) return 0;
        int64_t prev=-1;
        for (int64_t j=p[i];j<p[i+1];++j) {
            if (q[j]<=prev || q[j]>=n || !__builtin_isfinite(v[j])) return 0;
            prev=q[j];
        }
    }
    return 1;
}

/* Offsets in an opaque factor are copied as bits, never converted
   from potentially non-finite floating values to integer indices. */
LIN_INLINE int64_t lin_offset(const double *f, int64_t i) {
    int64_t off;
    __builtin_memcpy(&off,f+i,sizeof(off));
    return off;
}

/* Exact skyline eligibility, in natural order. If every row after
   the first begins strictly left of its diagonal, each row reaches
   its predecessor: induction on the row, then on the reached column.
   Hence the structural fill of row i is exactly [first(i), i).
   Disconnected prefixes or broad profiles retain the sparse tree path. */
AVX2_FMA static void lin_profile(FastList *out, LinIndex n, LinIndex budget,
                                const LinIndex *p, const LinIndex *q, const double *v) {
    LinIndex width=0, total=0;
    for (LinIndex i=0;i<n;++i) {
        if (p[i]==p[i+1]) return;
        LinIndex len=i-q[p[i]];
        if (len<(i!=0) || len>1024 || len>budget-total) return;
        total+=len;
        if (width<len) width=len;
        int diagonal=0;
        for (LinIndex t=p[i];t<p[i+1];++t) {
            LinIndex j=q[t];
            if (j==i) { diagonal=1; continue; }
            LinIndex l=p[j], r=p[j+1];
            while (l<r) {
                LinIndex h=l+(r-l)/2;
                if (q[h]<i) l=h+1; else r=h;
            }
            if (l==p[j+1] || q[l]!=i || v[l]!=v[t]) return;
        }
        if (!diagonal) return;
    }
    if (total > (INT64_MAX-64)/8-2*n-1) return;
    FastList data;
    fast_rt_list_alloc(&data,2*n+1+total,8);
    double *f=(double *)data.data;
    LinIndex pos=n+1;
    for (LinIndex i=0;i<n;++i) {
        __builtin_memcpy(f+i,&pos,8);
        LinIndex left=q[p[i]];
        for (LinIndex j=0;j<=i-left;++j) f[pos+j]=0;
        for (LinIndex t=p[i];t<p[i+1] && q[t]<=i;++t) f[pos+q[t]-left]=v[t];
        pos+=i-left+1;
    }
    __builtin_memcpy(f+n,&pos,8);
    double *column=fast_rt_alloc(8*width);
    for (LinIndex k=0;k<n;++k) {
        double d=f[lin_offset(f,k+1)-1];
        if (!(d>0) || !__builtin_isfinite(d)) return;
        LinIndex end=k+1+width<n ? k+1+width : n;
        for (LinIndex i=k+1;i<end;++i) {
            LinIndex from=lin_offset(f,i), to=lin_offset(f,i+1);
            LinIndex j=to-1-(i-k);
            if (j<from) { column[i-k-1]=0; continue; }
            double s=f[j], ell=s/d;
            column[i-k-1]=s;
            f[j]=ell;
            lin_sub(f+j+1,column,ell,i-k);
        }
    }
    *out=data;
}

AVX2_FMA static void lin_solve(FastList *out, LinIndex n, const double *f, LinIndex size,
                              const double *b) {
    if (size<2*n+1 || lin_offset(f,0)!=n+1 || lin_offset(f,n)!=size) return;
    FastList data;
    fast_rt_list_alloc(&data,n,8);
    double *x=(double *)data.data;
    for (LinIndex i=0;i<n;++i) {
        LinIndex start=lin_offset(f,i), end=lin_offset(f,i+1);
        if (end<=start || end>size || end-start>i+1) return;
        LinIndex len=end-start-1;
        x[i]=b[i]-lin_dot(f+start,x+i-len,len);
    }
    for (LinIndex i=0;i<n;++i) x[i]/=f[lin_offset(f,i+1)-1];
    for (LinIndex i=n;i-- > 0;) {
        LinIndex start=lin_offset(f,i), len=lin_offset(f,i+1)-start-1;
        if (!__builtin_isfinite(x[i])) return;
        lin_sub(x+i-len,f+start,x[i],len);
    }
    *out=data;
}

typedef struct {
    LinIndex n;
    const LinIndex *p, *q;
    const double *v;
    double *below, *diagonal, *above;
} LinearCSR;

LIN_INLINE double lin_row(const LinearCSR *a, const double *x, LinIndex i) {
    double s=0;
    for (LinIndex j=a->p[i];j<a->p[i+1];++j) s+=a->v[j]*x[a->q[j]];
    return s;
}

/* Matrix action fused with the search-direction product. Three
   contiguous diagonals avoid gathering x through indices each iteration. */
AVX2_FMA static double lin_product(const LinearCSR *a, const double *x,
                                  double *restrict y, const double *w) {
    LinIndex n=a->n, i=0;
    double sum=0;
    if (a->diagonal) {
        y[0]=a->diagonal[0]*x[0]+a->above[0]*x[1];
        sum=y[0]*w[0];
        __m256d accum=_mm256_setzero_pd();
        for (i=1;i<=n-5;i+=4) {
            __m256d z=_mm256_mul_pd(_mm256_loadu_pd(a->below+i),_mm256_loadu_pd(x+i-1));
            z=_mm256_fmadd_pd(_mm256_loadu_pd(a->diagonal+i),_mm256_loadu_pd(x+i),z);
            z=_mm256_fmadd_pd(_mm256_loadu_pd(a->above+i),_mm256_loadu_pd(x+i+1),z);
            _mm256_storeu_pd(y+i,z);
            accum=_mm256_fmadd_pd(z,_mm256_loadu_pd(w+i),accum);
        }
        sum+=lin_sum(accum);
    }
    for (;i<n;++i) {
        double s=lin_row(a,x,i);
        y[i]=s; sum+=s*w[i];
    }
    return sum;
}

/* The second BiCGSTAB update uses r itself as dx, so load it before
   publishing the new residual. No scratch allocation inside iterations. */
AVX2_FMA static double lin_update(LinIndex n, double *restrict x, double *r,
                                double alpha, const double *dx, const double *dr) {
    __m256d acc=_mm256_setzero_pd(), t=_mm256_set1_pd(alpha);
    LinIndex i=0;
    for (;i<=n-4;i+=4) {
        __m256d next=_mm256_fnmadd_pd(t,_mm256_loadu_pd(dr+i),_mm256_loadu_pd(r+i));
        __m256d ans=_mm256_fmadd_pd(t,_mm256_loadu_pd(dx+i),_mm256_loadu_pd(x+i));
        _mm256_storeu_pd(x+i,ans);
        _mm256_storeu_pd(r+i,next);
        acc=_mm256_fmadd_pd(next,next,acc);
    }
    double sum=lin_sum(acc);
    for (;i<n;++i) {
        x[i]+=alpha*dx[i];
        r[i]-=alpha*dr[i];
        sum+=r[i]*r[i];
    }
    return sum;
}

AVX2_FMA static int lin_krylov(const LinearCSR *a, const double *b, double *x, double *r,
                              double *p, double *v, double *t, double goal,
                              LinIndex steps, int bi) {
    LinIndex n=a->n;
    double rho=0, alpha=1, omega=1;
    for (LinIndex i=0;i<n;++i) {
        x[i]=0; r[i]=p[i]=b[i];
    }
    double rr=lin_dot(r,r,n);
    if (!__builtin_isfinite(rr)) return 0;
    if (jacobi_root(rr)<=goal) return 1;
    for (LinIndex it=0;it<steps;++it) {
        double old=rho;
        rho=bi && it ? lin_dot(b,r,n) : rr;
        if (rho==0 || !__builtin_isfinite(rho)) return 0;
        if (it) {
            if (bi) {
                double beta=(rho/old)*(alpha/omega);
                for (LinIndex i=0;i<n;++i) p[i]=r[i]+beta*(p[i]-omega*v[i]);
            } else {
                double beta=rho/old;
                for (LinIndex i=0;i<n;++i) p[i]=r[i]+beta*p[i];
            }
        }
        double den=lin_product(a,p,v,bi ? b : p);
        if ((bi ? den==0 : den<=0) || !__builtin_isfinite(den)) return 0;
        alpha=rho/den;
        rr=lin_update(n,x,r,alpha,p,v);
        if (!__builtin_isfinite(rr)) return 0;
        if (jacobi_root(rr)<=goal) return 1;
        if (bi) {
            double ts=lin_product(a,r,t,r);
            double tt=lin_dot(t,t,n);
            if (tt==0 || !__builtin_isfinite(tt)) return 0;
            omega=ts/tt;
            if (omega==0 || !__builtin_isfinite(omega)) return 0;
            rr=lin_update(n,x,r,omega,r,t);
            if (!__builtin_isfinite(rr)) return 0;
            if (jacobi_root(rr)<=goal) return 1;
        }
    }
    return 0;
}

/* Recompute in CSR order without contraction. Scale by the original
   absolute tolerance to avoid overflow/underflow from squaring errors. */
static int lin_check(const LinearCSR *a, const double *x, const double *b, double tol) {
#pragma clang fp contract(off)
    double sum=0;
    for (LinIndex i=0;i<a->n;++i) {
        if (!__builtin_isfinite(x[i])) return 0;
        double s=0;
        for (LinIndex j=a->p[i];j<a->p[i+1];++j) s+=a->v[j]*x[a->q[j]];
        double e=(s-b[i])/tol;
        sum+=e*e;
    }
    return sum<=1;
}

AVX2_FMA static void lin_iterative(FastList *out, LinearCSR *a, const double *b,
                                 double tol, LinIndex limit, int bi, LinIndex z) {
    LinIndex n=a->n;
    double peak=0;
    for (LinIndex i=0;i<n;++i) {
        if (!__builtin_isfinite(b[i])) return;
        peak=lin_max(peak,LIN_ABS(b[i]));
    }
    if (peak>1e100 || (peak!=0 && peak<1e-100)) return;
    int tri=z==3*n-2;
    for (LinIndex i=0;tri && i<n;++i) {
        LinIndex start=i ? 3*i-1 : 0;
        if (a->p[i]!=start || a->q[3*i]!=i ||
            (i && a->q[3*i-1]!=i-1) || (i+1<n && a->q[3*i+1]!=i+1)) tri=0;
    }
    double *r=fast_rt_alloc(n*8*(3+bi+3*tri)), *p=r+n, *v=p+n, *t=v+n;
    if (tri) {
        a->below=t+bi*n; a->diagonal=a->below+n; a->above=a->diagonal+n;
        for (LinIndex i=0;i<n;++i) {
            a->below[i]=i ? a->v[3*i-1] : 0;
            a->diagonal[i]=a->v[3*i];
            a->above[i]=i+1<n ? a->v[3*i+1] : 0;
        }
    }
    FastList result;
    fast_rt_list_alloc(&result,n,8);
    double *x=(double *)result.data;
    if (lin_krylov(a,b,x,r,p,v,t,tol,limit,bi) && lin_check(a,x,b,tol)) *out=result;
}
#undef LIN_INLINE
#undef LIN_ABS
#endif

/* All spans use the FastList representation. A packed forward view
   has span (2*len + owner_bit), including slices with owner_bit zero.
   Linked and backward views request the portable library path. */
void fast_rt_sparse_f64(FastList *out, int64_t mode, int64_t n, int64_t bits, int64_t limit,
                        const int64_t *p, int64_t ps, const int64_t *q, int64_t qs,
                        const double *v, int64_t vs, const double *rhs, int64_t bs) {
    *out=(FastList){0,0};
#ifdef FASTHS_AVX2
    if (mode<0 || mode>3 || n<3 || n>INT64_MAX/8192 || limit<0 || vs<=0 ||
        vs/2>INT64_MAX/8 || !v || simd_features()!=3) return;
    if (mode!=2 && (bs<=0 || bs/2!=n || !rhs)) return;
    if (mode==3) {
        lin_solve(out,n,v,vs/2,rhs);
        return;
    }
    if (ps<=0 || ps/2!=n+1 || qs<=0 || qs/2!=vs/2 || !p || !q ||
        !lin_csr(n,vs/2,p,q,v)) return;
    if (mode==2) {
        lin_profile(out,n,limit,p,q,v);
        return;
    }
    union {int64_t bits; double x;} eps={.bits=bits};
    if (!(eps.x>0) || !__builtin_isfinite(eps.x)) return;
    LinearCSR a={n,p,q,v,0,0,0};
    lin_iterative(out,&a,rhs,eps.x,limit,mode==1,vs/2);
#endif
}
