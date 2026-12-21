/* differential test. Build this TU with ASan and UBSan. The
   malloc/free, strtod and libm dependencies below are solely test oracles. */
#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#define FAST_POOL_SIZE (256ULL<<20)
#include "../rt/fastrt.c"

static unsigned seed = 419;
static unsigned draw(void) {
    seed ^= seed<<13;
    seed ^= seed>>17;
    seed ^= seed<<5;
    return seed;
}

static void codec(void) {
    const char *alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    for (int n=0; n<=2048; ++n) {
        fast_rt_region_enter(65536);
        int shift = n%32;
        unsigned char *start = malloc(n+shift+1);
        unsigned char *p = start+shift+1;
        for (int i=0; i<n; ++i) p[i] = draw();
        FastStr enc, dec;
        fast_rt_base64(&enc, 0, (const char *)p, n);
        assert(enc.len == (n+2)/3*4);
        int used = (8*n+5)/6;
        for (int i=0; i<used; ++i) {
            unsigned x = 0;
            for (int j=i*6; j<i*6+6; ++j)
                x = 2*x + (j < n*8 ? (p[j/8] >> (7-j%8))&1 : 0);
            assert(enc.ptr[i] == alphabet[x]);
        }
        for (int i=used; i<enc.len; ++i) assert(enc.ptr[i] == '=');
        char *text = malloc(used+shift+1);
        char *raw = text+shift+1;
        memcpy(raw,enc.ptr,used);
        fast_rt_base64(&dec, 1, raw, used);
        assert(dec.len == n && !memcmp(p, dec.ptr, n));
        for (int i=0;i<used;++i) {
            if (raw[i] == '/') raw[i] = '_';
            else if (raw[i] == '+') raw[i] = '-';
        }
        fast_rt_base64(&dec, 2, raw, used);
        assert(dec.len == n && !memcmp(p, dec.ptr, n));
        free(start);
        free(text);
        fast_rt_region_exit();
    }
    for (int pos=0; pos<160; ++pos) {
        fast_rt_region_enter(65536);
        char text[160];
        memset(text,'A',sizeof text);
        for (int c=0; c<256; ++c) {
            FastStr result;
            text[pos] = (char)c;
            fast_rt_base64(&result, 1, text, sizeof text);
            const char *digit = memchr(alphabet,c,64);
            assert(result.len == (digit ? 120 : 0));
            if (digit) {
                unsigned word = (unsigned)(digit-alphabet) << (18-6*(pos%4));
                for (int j=0; j<120; ++j) {
                    int expected = j/3 == pos/4 ? (word >> (16-8*(j%3)))&255 : 0;
                    assert((unsigned char)result.ptr[j] == expected);
                }
            }
        }
        fast_rt_region_exit();
    }
}

static void bit_folds(void) {
    unsigned saved = seed;
    for (int n=0; n<=513; ++n) {
        int64_t *data = n ? malloc((size_t)n*sizeof *data) : NULL;
        uint64_t expected[] = {0, 0, UINT64_MAX};
        for (int i=0; i<n; ++i) {
            uint64_t x = (uint64_t)draw()<<32;
            x |= draw();
            if (n%3 == 0) x |= 0x8080808080808080ULL;
            if (n%3 == 1) x &= 0x0f0f0f0f0f0f0f0fULL;
            data[i] = (int64_t)x;
            expected[0] ^= x;
            expected[1] |= x;
            expected[2] &= x;
        }
        for (int op=3; op<=5; ++op) {
            assert((uint64_t)fast_rt_reduce_int(data, n, op) == expected[op-3]);
            assert((uint64_t)fast_rt_reduce_int(n ? data+n-1 : NULL, -n, op) == expected[op-3]);
        }
        free(data);
    }
    seed = saved;
    puts("514 lengths, three bit folds in both directions OK");
}

/* Exercise the portable kernel even on hosts with packed matrix tiles.
   Each right edge ends exactly at the end of the allocated buffer. */
static void ordered_tiles(void) {
    const int shapes[][3] = {{2,4,4},{3,15,16},{3,16,16},{1,4,8},{3,63,7},{4,64,8},{5,65,9},
                             {4,65,12},{5,32,23},{5,32,24},{5,32,25},{6,63,39},
                             {3,63,15},{4,64,16},{5,65,17},{7,127,31},{9,129,33}};
    for (size_t s=0; s<sizeof shapes/sizeof *shapes; ++s) {
        int m=shapes[s][0], k=shapes[s][1], n=shapes[s][2];
        char *a=malloc(8*m*k+1), *b=malloc(8*k*n+3), *c=malloc(8*m*n+5);
        for (int i=0; i<m*k; ++i) mat_write(a+1,i,(i%23-11)/17.0);
        for (int i=0; i<k*n; ++i) mat_write(b+3,i,(i%31-15)/19.0);
        for (int first=0; first<m; first+=4) {
            memset(c,0xa5,8*m*n+5);
            mat_ordered_rows(c+5,a+1,b+3,first,m,k,n);
            for (int i=0; i<8*first*n+5; ++i) assert((unsigned char)c[i] == 0xa5);
            for (int i=first; i<m; ++i) for (int j=0; j<n; ++j) {
                double sum = 0;
                for (int t=0; t<k; ++t) {
                    volatile double product = ((i*k+t)%23-11)/17.0 * (((t*n+j)%31-15)/19.0);
                    sum += product;
                }
                double actual = mat_read(c+5,i*n+j);
                assert(!memcmp(&sum,&actual,sizeof sum));
            }
        }
        free(a);
        free(b);
        free(c);
    }
    puts("unaligned ordered tiles and untouched prefix rows OK");
}

static void matrices(int fused) {
    const int shapes[][3] = {{0,5,8},{4,0,12},{8,2,0},{1,1,1},{3,17,11},
        {4,1,12},{4,2,12},{4,3,12},{4,4,12},{4,5,12},{5,6,13},{8,300,24},
        {4,9,12},{4,10,12},{4,11,12},{8,383,24},{8,384,24},{8,385,24},
        {11,301,29},{129,385,25},{4,769,757},{8,769,767},{8,3,756},{8,599,13},{121,17,505},{120,37,504},{7,601,17},{125,301,507}};
    long tested = 0;
    for (size_t i=0; i<sizeof shapes/sizeof *shapes; ++i) {
        int m=shapes[i][0], k=shapes[i][1], n=shapes[i][2];
        double *a = malloc((m*k+1)*8), *b = malloc((k*n+1)*8);
        for (int j=0; j<m*k; ++j) a[j] = ((int)draw())/997.0;
        for (int j=0; j<k*n; ++j) b[j] = ((int)draw())/103.0;
        for (int mode=0; mode<3; ++mode) {
            fast_rt_region_enter(8<<20);
            FastStr result;
            fast_rt_matmul_f64(&result, mode,m,k,n,(char *)a,m*k*8,(char *)b,k*n*8);
            assert(result.len == m*n*8);
            for (int r=0; r<m; ++r) for (int c=0; c<n; ++c) {
                double ref = 0;
                for (int t=0; t<k; ++t) {
                    double x=a[r*k+t], y=b[t*n+c];
                    if (fused && mode) ref = fma(x,y,ref);
                    else { volatile double prod = x*y; ref = ref+prod; }
                }
                assert(!memcmp(result.ptr+8*(r*n+c),&ref,8));
                ++tested;
            }
            fast_rt_region_exit();
        }
        free(a);
        free(b);
    }
    printf("matrix elements %ld, FMA %d\n",tested,fused);
}

/* Compare every output on both sides of the subdivision thresholds.
   Non-dyadic inputs exercise cancellation as well as the zero padding.
   Independent extended precision checks keep the comparison anchored. */
static void reassociated(int fused) {
    if (!fused) return;
    const int sizes[] = {895,896,897,1336,1337,1500};
    for (unsigned t=0;t<sizeof sizes/sizeof *sizes;++t) {
        int n=sizes[t], bytes=n*n*8;
        double *a=malloc(bytes), *b=malloc(bytes);
        for (int k=0;k<n*n;++k) {
            a[k]=(int)draw()/2147483649.0;
            b[k]=(int)draw()/2147483651.0;
        }
        fast_rt_region_enter(128<<20);
        FastStr strict, fast;
        fast_rt_matmul_f64(&strict,1,n,n,n,(char*)a,bytes,(char*)b,bytes);
        fast_rt_matmul_f64(&fast,2,n,n,n,(char*)a,bytes,(char*)b,bytes);
        assert(strict.len==bytes && fast.len==bytes);
        double worst=0;
        for (int k=0;k<n*n;++k) {
            double ref=mat_read(strict.ptr,k), actual=mat_read(fast.ptr,k);
            double err=fabs(actual-ref);
            assert(err<=64*n*0x1p-52);
            if (err>worst) worst=err;
            if (k%4093==0 || k==n*n-1) {
                long double exact=0;
                for (int j=0;j<n;++j)
                    exact+=(long double)a[k/n*n+j]*b[j*n+k%n];
                assert(fabsl(exact-actual)<=64*n*0x1p-52);
            }
        }
        printf("square %d: %d entries, max difference %.3g\n",n,n*n,worst);
        fast_rt_region_exit();
        free(a);
        free(b);
    }
}

static void jacobi(int fused) {
    const int shapes[][2] = {{11,5},{41,17},{64,32},{101,48},{256,128}};
    for (unsigned t=0;t<sizeof shapes/sizeof *shapes;++t) {
        int m=shapes[t][0], n=shapes[t][1], bytes=m*n*8;
        double *a=malloc(bytes);
        for (int j=0;j<m*n;++j) a[j]=(int)draw()/2147483648.0;
        fast_rt_region_enter(4<<20);
        FastStr z;
        union { double x; int64_t bits; } eps={.x=1e-13};
        fast_rt_jacobi_f64(&z,m,n,eps.bits,96,(char *)a,bytes);
        assert(z.len==(fused ? bytes+n*n*8 : 0));
        if (fused) {
            const double *av=(const double *)z.ptr, *v=av+m*n;
            for (int i=0;i<n;++i) {
                for (int j=0;j<n;++j) {
                    long double p=0, q=0, x=0, y=0;
                    for (int k=0;k<n;++k) p+=(long double)v[i*n+k]*v[j*n+k];
                    for (int k=0;k<m;++k) {
                        long double u=av[i*m+k], w=av[j*m+k];
                        q+=u*w;
                        x+=u*u;
                        y+=w*w;
                    }
                    assert(fabsl(p-(i==j))<1e-12L);
                    assert(x>0 && y>0);
                    if (i!=j) assert(fabsl(q)<1.01e-13L*sqrtl(x*y));
                }
                for (int j=0;j<m;++j) {
                    long double p=0;
                    for (int k=0;k<n;++k) p+=(long double)a[j*n+k]*v[i*n+k];
                    assert(fabsl(p-av[i*m+j])<1e-12L);
                }
            }
        }
        fast_rt_jacobi_f64(&z,m,n,0,96,(char *)a,bytes);
        assert(z.len==0);
        fast_rt_jacobi_f64(&z,m,n,eps.bits,-1,(char *)a,bytes);
        assert(z.len==0);
        memset(a,0,bytes);
        fast_rt_jacobi_f64(&z,m,n,eps.bits,96,(char *)a,bytes);
        assert(z.len==0);
        fast_rt_region_exit();
        free(a);
    }
    puts("Jacobi views, column angles, right vectors and fallback OK");
}

static void extreme(int fused) {
    if (!fused) return;
    const int n=897, bytes=n*n*8;
    double *a=calloc(n*n,8), *b=calloc(n*n,8);
    /* The first pair of diagonal blocks would overflow on addition. */
    a[0]=a[452*n+452]=0x1.8p1023;
    fast_rt_region_enter(48<<20);
    FastStr out;
    fast_rt_matmul_f64(&out,2,n,n,n,(char *)a,bytes,(char *)b,bytes);
    assert(out.len==bytes);
    for (int i=0;i<n*n;++i) assert(mat_read(out.ptr,i)==0);
#ifdef FASTHS_AVX2
    b[n*n-1]=0x1p490;
    assert(mat_moderate((char *)b,n*n));
    b[n*n-1]=INFINITY;
    assert(!mat_moderate((char *)b,n*n));
    b[3]=NAN;
    assert(!mat_moderate((char *)b,n*n-1));
#endif
    fast_rt_region_exit();
    free(a);
    free(b);
}

static void decimals(void) {
    for (int trial=0; trial<50000; ++trial) {
        char input[128];
        int n=snprintf(input,sizeof input,"%s%u.",trial%2 ? "-" : "",draw()%10);
        int count = 1+trial%23;
        for (int j=0;j<count;++j) input[n++] = (char)('0'+draw()%10);
        n += snprintf(input+n,sizeof input-n,"e%+d",(int)(draw()%703)-360);
        strcpy(input+n,",\"other\":123456789");
        char *end;
        double got, expected = strtod(input,&end);
        assert(end == input+n);
        ColPtr stop = col_number((ColPtr)input,(ColPtr)input+strlen(input),&got);
        assert(stop == (ColPtr)end && !memcmp(&got,&expected,8));
    }
}

int fast_main(int argc, char **argv) {
    fast_rt_init(argc,argv);
    fast_rt_region_enter(192<<20);
    int fused = 0;
#ifdef FASTHS_AVX2
    fused = simd_features()==3;
#endif
    codec();
    bit_folds();
    ordered_tiles();
    matrices(fused);
    reassociated(fused);
    decimals();
    jacobi(fused);
    extreme(fused);
    fast_rt_region_exit();
    puts("2049 lengths, 40960 byte substitutions, 50000 decimals OK");
    return 0;
}
