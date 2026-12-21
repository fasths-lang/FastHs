/* Invoke the actual ABI directly so a fallback cannot mask a failure. */
#include <assert.h>
#include <math.h>
#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#define FAST_POOL_SIZE (16ULL<<20)
#include "../rt/fastrt.c"

static int64_t bits(double value) {
    int64_t result;
    memcpy(&result,&value,8);
    return result;
}

static void dense(int n, int active) {
    int len=n*n*8;
    char *base=malloc(len+1), *a=base+1;
    unsigned seed=n+107;
    for (int i=0;i<n*n;++i) {
        seed=1664525*seed+1013904223u;
        mat_write(a,i,(double)(seed>>12)/524288-1);
    }
    FastStr out;
    int64_t eps=bits(1e-14);
    fast_rt_schur_f64(&out,n,n,eps,128*n,a,len-1);
    assert(!out.len);
    fast_rt_schur_f64(&out,INT64_MAX,INT64_MAX,eps,100,a,len);
    assert(!out.len);
    fast_rt_schur_f64(&out,n,n,bits(NAN),100,a,len);
    assert(!out.len);
    fast_rt_schur_f64(&out,n,n,eps,0,a,len);
    assert(!out.len);
    fast_rt_schur_f64(&out,n,n,eps,128*n,a,len);
    if (!active) assert(!out.len);
    else {
        assert(out.len==2*len);
        const double *t=(const double *)out.ptr, *q=t+n*n;
        for (int i=0;i<n;++i) for (int j=0;j<n;++j) {
            double dot=0, err=0;
            for (int k=0;k<n;++k) {
                dot+=q[k*n+i]*q[k*n+j];
                err+=mat_read(a,i*n+k)*q[k*n+j]-q[i*n+k]*t[k*n+j];
            }
            assert(fabs(dot-(i==j))<2e-12 && fabs(err)<5e-12);
            if (i>j+1) assert(t[i*n+j]==0);
        }
    }
    mat_write(a,n,INFINITY);
    fast_rt_schur_f64(&out,n,n,eps,128*n,a,len);
    assert(!out.len);
    free(base);
}

static void sparse_case(int n, int reach, int active) {
    int64_t *p=malloc(8*(n+1)), *q=malloc(8*n*n);
    double *v=malloc(8*n*n), *rhs=malloc(8*n);
    int z=0, fill=0;
    for (int i=0;i<n;++i) {
        p[i]=z;
        rhs[i]=0;
        for (int j=0;j<n;++j) {
            int distance=abs(i-j);
            if (distance!=0 && distance!=1 && distance!=reach) continue;
            q[z]=j;
            v[z]=distance==0 ? 6 : -0.5;
            rhs[i]+=v[z]*(1+(j%7));
            ++z;
        }
        fill+=i-q[p[i]];
    }
    p[n]=z;
    int64_t ps=2*(n+1)+1, zs=2*z+1, bs=2*n+1;
    FastList out, factor;
    for (int mode=0;mode<=2;++mode) {
        int limit=mode==2 ? fill : 100;
        fast_rt_sparse_f64(&out,mode,n,bits(1e-10),limit,p,ps,q,zs,v,zs,rhs,bs);
        if (!active) { assert(!out.span); continue; }
        if (mode==2) {
            factor=out;
            assert(factor.span/2==2*n+1+fill);
            fast_rt_sparse_f64(&out,2,n,0,fill-1,p,ps,q,zs,v,zs,0,0);
            assert(!out.span);
            fast_rt_sparse_f64(&out,3,n,0,0,0,0,0,0,(double *)factor.data,factor.span,rhs,bs);
        }
        assert(out.span==bs);
        for (int i=0;i<n;++i)
            assert(fabs(((double *)out.data)[i]-(1+i%7))<1e-9);
    }
    if (active) {
        int64_t neg=-1;
        memcpy(factor.data+8,&neg,8);
        fast_rt_sparse_f64(&out,3,n,0,0,0,0,0,0,(double *)factor.data,factor.span,rhs,bs);
        assert(!out.span);
    }
    v[1]=-0.7;
    fast_rt_sparse_f64(&out,2,n,0,fill,p,ps,q,zs,v,zs,0,0);
    assert(!out.span);
    fast_rt_sparse_f64(&out,0,n,bits(1e-10),10,p,-ps,q,zs,v,zs,rhs,bs);
    assert(!out.span);
    fast_rt_sparse_f64(&out,1,n,bits(1e-10),10,p,ps,q,zs,v,zs,rhs,bs-2);
    assert(!out.span);
    q[z-1]=n;
    fast_rt_sparse_f64(&out,0,n,bits(1e-10),10,p,ps,q,zs,v,zs,rhs,bs);
    assert(!out.span);
    p[1]=z+1;
    fast_rt_sparse_f64(&out,2,n,0,fill,p,ps,q,zs,v,zs,0,0);
    assert(!out.span);
    free(p); free(q); free(v); free(rhs);
}

int fast_main(int argc,char **argv) {
    fast_rt_init(argc,argv);
    int active=0;
#ifdef FASTHS_AVX2
    active=simd_features()==3;
#endif
    for (int n=3;n<=129;++n) {
        fast_rt_region_enter(8<<20);
        if (n<=40 || n%16==0) dense(n,active);
        sparse_case(n,1,active);
        sparse_case(n,n/3+1,active);
        fast_rt_region_exit();
    }
    puts(active ? "AVX2/FMA Schur, profile LDL, CG, BiCGSTAB and malformed inputs OK" :
                  "portable fallback selection and malformed inputs OK");
    return 0;
}
