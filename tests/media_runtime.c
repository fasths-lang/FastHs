/* scalar and vector differential tests with unaligned exact extents. */
#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#define FAST_POOL_SIZE (16ULL<<20)
#include "../rt/fastrt.c"

static void reuse(int op, const char *a, int64_t n, const char *b, int64_t m,
                  FastStr expected) {
    char *raw=fast_rt_alloc(n+63);
    memset(raw,0x7e,n+63);
    unsigned char *cursor=fast_rt_cur_ptr;
    int64_t off=fast_rt_media_into(4,raw,n+63,"",0,"",0);
    char *dest=raw+off;
    assert(off>=0 && off<64 && (uintptr_t)dest%64==0);
    for (int64_t i=0;i<n+63;i++) assert(!raw[i]);
    assert(fast_rt_media_into(op,dest,n,a,n,b,m));
    assert(!memcmp(dest,expected.ptr,n));
    memcpy(dest,a,n);
    assert(fast_rt_media_into(op,dest,n,dest,n,b,m));
    assert(!memcmp(dest,expected.ptr,n));
    if (op==1 || op==3 || op==5) {
        memcpy(dest,b,m);
        assert(fast_rt_media_into(op,dest,n,a,n,dest,m));
        assert(!memcmp(dest,expected.ptr,n));
    }
    assert(!fast_rt_media_into(op,dest,n+1,a,n,b,m));
    assert(!fast_rt_media_into(op,dest,n,a,n,b,m+1));
    assert(!fast_rt_media_into(-1,dest,n,a,n,b,m));
    assert(!fast_rt_media_into(6,dest,n,a,n,b,m));
    if (n>1) {
        assert(!fast_rt_media_into(op,dest,n,dest+1,n,b,m));
        assert(!fast_rt_media_into(op,dest+1,n,dest,n,b,m));
    }
    assert(!memcmp(dest,expected.ptr,n));
    for (int64_t i=0;i<off;i++) assert(!raw[i]);
    for (int64_t i=off+n;i<n+63;i++) assert(!raw[i]);
    assert(fast_rt_cur_ptr==cursor);
}

static void pixels(int n, int offset) {
    unsigned char *x=malloc(n*4+offset), *y=malloc(n*4+offset+1);
    unsigned char *a=x+offset, *b=y+offset+1;
    for (int i=0;i<n;++i) {
        a[i*4]=i; a[i*4+1]=i*3; a[i*4+2]=255-i; a[i*4+3]=i/256+offset;
        for (int k=0;k<4;++k) b[i*4+k]=i*7+k;
    }
    const int modes[]={0,3,5};
    for (int k=0;k<3;++k) {
        int mode=modes[k];
        FastStr result;
        fast_rt_media_kernel(&result,mode,(char *)a,4*n,(char *)b,mode ? 4*n : 0);
        reuse(mode,(char *)a,4*n,(char *)b,mode ? 4*n : 0,result);
        assert(result.len==n*4);
        for (int i=0;i<4*n;++i) {
            int alpha=a[i/4*4+3];
            int premul=i%4==3 ? alpha : (a[i]*alpha+127)/255;
            int v=mode==3 ? a[i] : premul;
            if (mode) v+=(b[i]*(255-alpha)+127)/255;
            assert((unsigned char)result.ptr[i]==(v>255 ? 255 : v));
        }
    }
    free(x); free(y);
}

static void samples(int n) {
    char *x=malloc(2*n+1), *y=malloc(2*n+3);
    for (int i=0;i<n;++i) {
        int16_t a=i-32768, b=(i*17+32767);
        memcpy(x+1+2*i,&a,2); memcpy(y+3+2*i,&b,2);
    }
    FastStr result;
    fast_rt_media_kernel(&result,1,x+1,2*n,y+3,2*n);
    reuse(1,x+1,2*n,y+3,2*n,result);
    assert(result.len==2*n);
    for (int i=0;i<n;++i) {
        int16_t a,b,c;
        memcpy(&a,x+1+2*i,2); memcpy(&b,y+3+2*i,2); memcpy(&c,result.ptr+2*i,2);
        int s=a+b;
        assert(c==(s>32767 ? 32767 : s< -32768 ? -32768 : s));
    }
    free(x); free(y);
}

static void points(int n) {
    char *x=malloc(24*n+5);
    double matrix[12]={2,-3,.75,20,-3,.123,20,-8,12,1.234,-7,-3};
    for (int i=0;i<3*n;++i) mat_write(x+5,i,(i-90)/3.7);
    FastStr result;
    fast_rt_media_kernel(&result,2,x+5,24*n,(const char *)matrix,96);
    reuse(2,x+5,24*n,(const char *)matrix,96,result);
    assert(result.len==24*n);
    for (int j=0;j<3;++j) for (int i=0;i<n;++i) {
        long double z=matrix[4*j+3];
        for (int k=0;k<3;++k)
            z+=(long double)matrix[4*j+k]*mat_read(x+5,k*n+i);
        assert(fabsl(mat_read(result.ptr,j*n+i)-z)<1e-9L);
    }
    free(x);
}

int fast_main(int argc,char **argv) {
    fast_rt_init(argc,argv);
#if defined(__linux__)
    assert((uintptr_t)fast_pool%64==0);
#endif
    for (int i=0;i<=257;++i) {
        fast_rt_region_enter(6<<20);
        int n=i==257 ? 65536 : i;
        pixels(n,i%31+1); samples(n); points(n);
        fast_rt_region_exit();
    }
    /* First complete XYZ prefetch, vector and scalar tails, and planes
       large enough to exercise the out-of-cache path. */
    for (int i=257;i<=272;++i) {
        fast_rt_region_enter(1<<20);
        points(i);
        fast_rt_region_exit();
    }
    fast_rt_region_enter(14<<20);
    points(262147);
    fast_rt_region_exit();
    /* Cross the two-block threshold from below. Include a partial final
       vector, then cross the next full-vector boundary with unaligned inputs. */
    for (int delta=-1;delta<=17;++delta) {
        fast_rt_region_enter(6<<20);
        samples((1<<20)+delta);
        fast_rt_region_exit();
    }
    puts("RGBA, alpha, PCM16 and XYZ, lengths 0..256 and 65536, PCM 2 MiB boundary, exact aliases, invalid extents and no reuse allocation OK");
    return 0;
}
