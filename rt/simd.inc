/* Byte buffers always have explicit lengths. No input padding, writable
   aliases, hidden thread pool or external library is required. */
#ifdef FASTHS_AVX2
#include <immintrin.h>
#define AVX2 __attribute__((target("avx2")))
#define AVX2_FMA __attribute__((target("avx2,fma")))

/* The two 128-bit lanes take bytes 4..15 and 16..27. A 6-byte
   scalar prologue and a 28-byte availability test bound the load. */
AVX2 static inline __attribute__((always_inline)) __m256i b64_expand(const unsigned char *p, __m256i multiplier) {
    const __m256i order = _mm256_setr_epi8(
        5,4,6,5, 8,7,9,8, 11,10,12,11, 14,13,15,14,
        1,0,2,1, 4,3,5,4, 7,6,8,7, 10,9,11,10);
    __m256i x = _mm256_shuffle_epi8(_mm256_loadu_si256((const __m256i *)(p-4)), order);
    __m256i even = _mm256_mulhi_epu16(_mm256_and_si256(x, _mm256_set1_epi32(0x0fc0fc00)),
                                       _mm256_set1_epi32(0x04000040));
    __m256i odd = _mm256_mullo_epi16(_mm256_and_si256(x, _mm256_set1_epi32(0x003f03f0)),
                                     multiplier);
    __m256i s = _mm256_or_si256(even, odd);
    __m256i index = _mm256_sub_epi8(_mm256_subs_epu8(s, _mm256_set1_epi8(51)),
                                   _mm256_cmpgt_epi8(s, _mm256_set1_epi8(25)));
    const __m256i offsets = _mm256_broadcastsi128_si256(_mm_setr_epi8(
        65,71,-4,-4,-4,-4,-4,-4,-4,-4,-4,-4,-19,-16,0,0));
    return _mm256_add_epi8(s, _mm256_shuffle_epi8(offsets, index));
}

AVX2 static int64_t b64_encode_avx2(const unsigned char *p, int64_t len, unsigned char *q) {
    /* Load once. This avoids replacing one VPMULLW with two shifts and
       a blend competing with the byte shuffles on the same execution port. */
    static const volatile int factor = 0x01000010;
    __m256i multiplier = _mm256_set1_epi32(factor);
    int64_t i = 6;
#pragma clang loop unroll_count(4)
    for (; len-i >= 28; i += 24, q += 32)
        _mm256_storeu_si256((__m256i *)q, b64_expand(p+i, multiplier));
    return i;
}

/* Split the 0x2 nibble at '+' so each class has just one boundary.
   Add its bias to the original byte: bit 7 is set iff invalid. Negative
   signed bytes never take the split, and even 0x80..0x8f + 5 stays negative. */
AVX2 static inline __attribute__((always_inline)) __m256i
b64_contract(const unsigned char *p, unsigned char *q) {
    const __m256i bias = _mm256_broadcastsi128_si256(_mm_setr_epi8(
        -128,-128,-43,-47,70,-65,37,-97,5,0,0,0,0,0,0,0));
    const __m256i deltas = _mm256_broadcastsi128_si256(_mm_setr_epi8(
        0,0,19,16,4,-65,-65,-71,-71,0,0,0,0,0,0,0));
    const __m256i order = _mm256_broadcastsi128_si256(_mm_setr_epi8(
        2,1,0, 6,5,4, 10,9,8, 14,13,12, 0,0,0,0));
    __m256i x = _mm256_loadu_si256((const __m256i *)p);
    __m256i hi = _mm256_and_si256(_mm256_srli_epi16(x, 4), _mm256_set1_epi8(15));
    __m256i index = _mm256_sub_epi8(hi, _mm256_cmpgt_epi8(x, _mm256_set1_epi8('+')));
    __m256i bad = _mm256_add_epi8(x, _mm256_shuffle_epi8(bias, index));
    __m256i s = _mm256_add_epi8(x, _mm256_shuffle_epi8(deltas, index));
    __m256i pairs = _mm256_maddubs_epi16(s, _mm256_set1_epi16(0x0140));
    __m256i words = _mm256_madd_epi16(pairs, _mm256_set1_epi32(0x00011000));
    __m256i bytes = _mm256_shuffle_epi8(words, order);
    _mm256_storeu_si256((__m256i *)q, _mm256_permutevar8x32_epi32(bytes, _mm256_setr_epi32(0,1,2,4,5,6,0,1)));
    return bad;
}

AVX2 static int64_t b64_decode_avx2(const unsigned char *p, int64_t size, unsigned char *q) {
    int64_t j = 0;
    __m256i bad = _mm256_setzero_si256();
    /* Each 32-byte store contributes 24 bytes. The next block (or
       scalar suffix) replaces the final eight bytes before publication. */
#pragma clang loop unroll_count(4)
    for (; size-j >= 32; j += 24, p += 32)
        bad = _mm256_or_si256(bad, b64_contract(p, q+j));
    return !_mm256_movemask_epi8(bad) ? j : -1;
}
#endif

static inline __attribute__((always_inline)) int b64_digit(unsigned c, int url) {
    if (c-'A' < 26) return c-'A';
    if (c-'a' < 26) return c-'a'+26;
    if (c-'0' < 10) return c-'0'+52;
    if (c == (unsigned)(url ? '-' : '+')) return 62;
    if (c == (unsigned)(url ? '_' : '/')) return 63;
    return -1;
}

static inline __attribute__((always_inline)) void b64_triple(const unsigned char *p, unsigned char *q) {
    static const char alphabet[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    q[0] = alphabet[p[0] >> 2];
    q[1] = alphabet[((p[0]&3) << 4) | (p[1] >> 4)];
    q[2] = alphabet[((p[1]&15) << 2) | (p[2] >> 6)];
    q[3] = alphabet[p[2]&63];
}

/* Mode 0 encodes standard Base64. Modes 1/2 decode unpadded standard
   or URL input. The library handles whitespace, padding and diagnostics.
   For a nonempty compact input, an empty result denotes rejection. */
void fast_rt_base64(FastStr *out, int64_t mode, const char *text, int64_t n) {
    const unsigned char *p = (const unsigned char *)text;
    out->ptr = "";
    out->len = 0;
    if (n <= 0) return;
    if (mode == 0) {
        if ((n-1)/3 >= INT64_MAX/4) fast_rt_panic("Base64 output too large");
        int64_t size = ((n-1)/3+1)*4;
        unsigned char *q = fast_rt_alloc(size);
        int64_t i = 0, j = 0;
#ifdef FASTHS_AVX2
        if (n >= 34 && simd_features() >= 2) {
            b64_triple(p, q);
            b64_triple(p+3, q+4);
            i = b64_encode_avx2(p, n, q+8);
            j = i/3*4;
        }
#endif
        for (; n-i >= 3; i += 3, j += 4) b64_triple(p+i, q+j);
        if (i < n) {
            unsigned char tail[3] = {p[i], n-i == 2 ? p[i+1] : 0, 0};
            b64_triple(tail, q+j);
            if (n-i == 1) q[j+2] = '=';
            q[j+3] = '=';
        }
        out->ptr = (const char *)q;
        out->len = size;
        return;
    }
    if ((mode != 1 && mode != 2) || (n&3) == 1) return;
    int64_t size = n/4*3 + ((n&3) ? (n&3)-1 : 0);
    unsigned char *q = fast_rt_alloc(size);
    int64_t i = 0, j = 0;
#ifdef FASTHS_AVX2
    if (mode == 1 && size >= 32 && simd_features() >= 2) {
        j = b64_decode_avx2(p, size, q);
        if (j < 0) return;
        i = j/3*4;
    }
#endif
    while (i < n) {
        int a = b64_digit(p[i], mode == 2), b = b64_digit(p[i+1], mode == 2);
        int c = n-i >= 3 ? b64_digit(p[i+2], mode == 2) : 0;
        int d = n-i >= 4 ? b64_digit(p[i+3], mode == 2) : 0;
        if ((a|b|c|d) < 0) return;
        q[j++] = (a<<2) | (b>>4);
        if (n-i >= 3) q[j++] = (b<<4) | (c>>2);
        if (n-i >= 4) q[j++] = (c<<6) | d;
        if (n-i <= 4) break;
        i += 4;
    }
    out->ptr = (const char *)q;
    out->len = size;
}

/* Matrices and the public binary accessors share a little-endian wire
   format. The scalar path also accepts byte-aligned slices. */
static inline __attribute__((always_inline)) double mat_read(const char *p, int64_t i) {
    union { uint64_t bits; double number; } v;
    __builtin_memcpy(&v.bits, p + 8*i, 8);
    if (binary_swap(8)) v.bits = __builtin_bswap64(v.bits);
    return v.number;
}

static inline __attribute__((always_inline)) void mat_write(char *p, int64_t i, double x) {
    union { uint64_t bits; double number; } v = {.number=x};
    if (binary_swap(8)) v.bits = __builtin_bswap64(v.bits);
    __builtin_memcpy(p + 8*i, &v.bits, 8);
}

static int64_t mat_bytes(int64_t m, int64_t n) {
    if (m < 0 || n < 0 || (m && n > (INT64_MAX/8)/m))
        fast_rt_panic("invalid matrix shape");
    return m*n*8;
}

#ifdef FASTHS_AVX2
/* Pack four rows of A and twelve columns of B into depth-major panels.
   KC bounds the L1 footprint, MC and NC the two reused L2 blocks. */
enum { MAT_MR=4, MAT_NR=12, MAT_KC=384, MAT_MC=128, MAT_NC=756 };

AVX2 static void mat_pack_a(double *dst, const char *a, int64_t k,
                             int64_t count, int64_t depth, const char *other, int sign) {
    for (int64_t i=0; i<count; i+=MAT_MR) {
        int64_t t=0;
        for (; t+4<=depth; t+=4) {
            const char *row = a + 8*(i*k+t);
            __m256d r0 = _mm256_loadu_pd((const double *)row);
            __m256d r1 = _mm256_loadu_pd((const double *)(row+8*k));
            __m256d r2 = _mm256_loadu_pd((const double *)(row+16*k));
            __m256d r3 = _mm256_loadu_pd((const double *)(row+24*k));
            if (sign) {
                const char *p=other+8*(i*k+t);
                __m256d s0=_mm256_loadu_pd((const double *)p);
                __m256d s1=_mm256_loadu_pd((const double *)(p+8*k));
                __m256d s2=_mm256_loadu_pd((const double *)(p+16*k));
                __m256d s3=_mm256_loadu_pd((const double *)(p+24*k));
                if (sign>0) {
                    r0=_mm256_add_pd(r0,s0); r1=_mm256_add_pd(r1,s1);
                    r2=_mm256_add_pd(r2,s2); r3=_mm256_add_pd(r3,s3);
                } else {
                    r0=_mm256_sub_pd(r0,s0); r1=_mm256_sub_pd(r1,s1);
                    r2=_mm256_sub_pd(r2,s2); r3=_mm256_sub_pd(r3,s3);
                }
            }
            __m256d x = _mm256_unpacklo_pd(r0,r1), y = _mm256_unpackhi_pd(r0,r1);
            __m256d z = _mm256_unpacklo_pd(r2,r3), w = _mm256_unpackhi_pd(r2,r3);
            _mm256_storeu_pd(dst,    _mm256_permute2f128_pd(x,z,0x20));
            _mm256_storeu_pd(dst+4,  _mm256_permute2f128_pd(y,w,0x20));
            _mm256_storeu_pd(dst+8,  _mm256_permute2f128_pd(x,z,0x31));
            _mm256_storeu_pd(dst+12, _mm256_permute2f128_pd(y,w,0x31));
            dst += 16;
        }
        for (; t<depth; ++t) {
            for (int r=0;r<MAT_MR;++r) {
                double x=mat_read(a,(i+r)*k+t);
                double y=sign ? mat_read(other,(i+r)*k+t) : 0;
                dst[r]=sign==0 ? x : sign>0 ? x+y : x-y;
            }
            dst += MAT_MR;
        }
    }
}

AVX2 static void mat_pack_b(double *dst, const char *b, int64_t n,
                             int64_t count, int64_t depth, const char *other, int sign) {
    int64_t j=0;
    for (; j+MAT_NR<=count; j+=MAT_NR) {
        for (int64_t t=0; t<depth; ++t) {
            const char *src = b + 8*(t*n+j);
            if (sign) {
                const char *p=other+8*(t*n+j);
                _Pragma("clang loop unroll(full)")
                for (int q=0;q<MAT_NR;q+=4) {
                    __m256d x=_mm256_loadu_pd((const double *)src+q);
                    __m256d y=_mm256_loadu_pd((const double *)p+q);
                    _mm256_storeu_pd(dst+q,sign>0 ? _mm256_add_pd(x,y) : _mm256_sub_pd(x,y));
                }
            } else __builtin_memcpy(dst, src, MAT_NR*8);
            dst += MAT_NR;
        }
    }
    if (j<count) {
        for (int64_t t=0; t<depth; ++t) {
            int64_t valid=count-j;
            for (int64_t u=0; u<valid; ++u) {
                double x=mat_read(b,t*n+j+u);
                double y=sign ? mat_read(other,t*n+j+u) : 0;
                dst[u]=sign==0 ? x : sign>0 ? x+y : x-y;
            }
            for (int64_t u=valid; u<MAT_NR; ++u) dst[u]=dst[0];
            dst += MAT_NR;
        }
    }
}

/* The 12 independent accumulators occupy 12 YMM registers. Keep
   separate multiply/add and explicitly contracted kernels distinct. */
#define MAT_ZERO(I) __m256d c##I##0 = zero, c##I##1 = zero, c##I##2 = zero
#define MAT_LOAD(I) \
    c##I##0 = _mm256_loadu_pd(c+(I)*n); \
    c##I##1 = _mm256_loadu_pd(c+(I)*n+4); \
    c##I##2 = _mm256_loadu_pd(c+(I)*n+8)
#define MAT_STEP(I,OP) do { \
    __m256d x = _mm256_broadcast_sd(a+(I)); \
    c##I##0 = OP(x, b0, c##I##0); \
    c##I##1 = OP(x, b1, c##I##1); \
    c##I##2 = OP(x, b2, c##I##2); \
} while (0)
#define MAT_STORE(I) \
    _mm256_storeu_pd(c+(I)*n, c##I##0); \
    _mm256_storeu_pd(c+(I)*n+4, c##I##1); \
    _mm256_storeu_pd(c+(I)*n+8, c##I##2)
#define MAT_SEPARATE(X,Y,Z) _mm256_add_pd(_mm256_mul_pd(X,Y), Z)
#ifdef _WIN32
/* Clang on Win64 can hoist loads from the next unrolled step, spilling
   live accumulators. This empty asm keeps the twelve sums in vector
   registers at the step boundary. It emits no instructions or fences. */
#define MAT_KEEP_SUMS() __asm__ volatile("" : \
    "+x"(c00), "+x"(c01), "+x"(c02), "+x"(c10), "+x"(c11), "+x"(c12), \
    "+x"(c20), "+x"(c21), "+x"(c22), "+x"(c30), "+x"(c31), "+x"(c32) :: "memory")
#else
#define MAT_KEEP_SUMS() ((void)0)
#endif
#define MAT_KERNEL(NAME,ATTR,OP) \
ATTR static void NAME(double *c, int64_t n, const double *a, const double *b, int64_t depth, int first) { \
    _Pragma("clang fp contract(off)") \
    __m256d zero = _mm256_setzero_pd(); \
    MAT_ZERO(0); MAT_ZERO(1); MAT_ZERO(2); MAT_ZERO(3); \
    if (!first) { MAT_LOAD(0); MAT_LOAD(1); MAT_LOAD(2); MAT_LOAD(3); } \
    _Pragma("clang loop unroll_count(5)") \
    for (int64_t t=0; t<depth; ++t) { \
        __m256d b0 = _mm256_loadu_pd(b); \
        __m256d b1 = _mm256_loadu_pd(b+4); \
        __m256d b2 = _mm256_loadu_pd(b+8); \
        MAT_STEP(0,OP); MAT_STEP(1,OP); MAT_STEP(2,OP); MAT_STEP(3,OP); \
        MAT_KEEP_SUMS(); \
        a += MAT_MR; b += MAT_NR; \
    } \
    MAT_STORE(0); MAT_STORE(1); MAT_STORE(2); MAT_STORE(3); \
}
MAT_KERNEL(mat_strict, AVX2, MAT_SEPARATE)
MAT_KERNEL(mat_fused, AVX2_FMA, _mm256_fmadd_pd)
#undef MAT_KERNEL
#undef MAT_KEEP_SUMS
#undef MAT_LOAD
#undef MAT_ZERO
#undef MAT_STEP
#undef MAT_STORE
#undef MAT_SEPARATE

static int64_t mat_min(int64_t x, int64_t y) { return x < y ? x : y; }

/* Copy only live columns between C and the scratch tile. Duplicate
   the first live column in dead lanes to preserve floating exceptions. */
static void mat_fringe(double *out, int64_t n, const double *pa, const double *pb,
                       int64_t depth, int first, int fused, int64_t live) {
    double temp[MAT_MR * MAT_NR];
    if (!first) {
        for (int r=0; r<MAT_MR; ++r)
            for (int c=0; c<MAT_NR; ++c)
                temp[r*MAT_NR+c] = out[r*n+(c<live ? c : 0)];
    }
    if (fused) mat_fused(temp, MAT_NR, pa, pb, depth, first);
    else mat_strict(temp, MAT_NR, pa, pb, depth, first);
    for (int r=0; r<MAT_MR; ++r)
        for (int c=0; c<live; ++c)
            out[r*n+c]=temp[r*MAT_NR+c];
}

static unsigned char *mat_scratch(int64_t m, int64_t k, int64_t cols) {
    int64_t kc = mat_min(k, MAT_KC), mc = mat_min(m, MAT_MC), nc = mat_min(cols, MAT_NC);
    return fast_rt_alloc(8*kc*(mc+((nc+MAT_NR-1)/MAT_NR)*MAT_NR)+63);
}

static void mat_product(double *c, int64_t m, int64_t k, int64_t n, int64_t cols,
                        const char *a, const char *b, int fused, unsigned char *scratch,
                        const char *aa, const char *bb, int as, int bs, int64_t lda, int64_t ldb) {
    int64_t kc = mat_min(k, MAT_KC), mc = mat_min(m, MAT_MC), nc = mat_min(cols, MAT_NC);
    double *pa = (double *)(scratch + (-(uintptr_t)scratch & 63));
    double *pb = pa + kc*mc;
    for (int64_t p=0; p<k; p+=kc) {
        int64_t depth = mat_min(k-p, kc);
        for (int64_t j=0; j<cols; j+=nc) {
            int64_t width = mat_min(cols-j, nc);
            int64_t bo=8*(p*ldb+j);
            mat_pack_b(pb, b+bo, ldb, width, depth, bb+bo, bs);
            for (int64_t i=0; i<m; i+=mc) {
                int64_t rows = mat_min(m-i, mc);
                int64_t ao=8*(i*lda+p);
                mat_pack_a(pa, a+ao, lda, rows, depth, aa+ao, as);
                int64_t x=0;
                for (; x+MAT_NR<=width; x+=MAT_NR) {
                    for (int64_t y=0; y<rows; y+=MAT_MR) {
                        double *out = c+(i+y)*n+(j+x);
                        if (fused) mat_fused(out, n, pa+y*depth, pb+x*depth, depth, !p);
                        else mat_strict(out, n, pa+y*depth, pb+x*depth, depth, !p);
                    }
                }
                if (x < width) {
                    for (int64_t y=0; y<rows; y+=MAT_MR)
                        mat_fringe(c+(i+y)*n+(j+x), n, pa+y*depth, pb+x*depth,
                                   depth, !p, fused, width-x);
                }
            }
        }
    }
}

static void mat_tiles(double *c, int64_t m, int64_t k, int64_t n, int64_t cols,
                      const char *a, const char *b, int fused, unsigned char *scratch) {
    mat_product(c,m,k,n,cols,a,b,fused,scratch,a,b,0,0,k,n);
}

/* Explicit reassociation mode. Limit subdivision to two levels. Each
   panel is a square of order h, padded at the right and bottom edges. */
static int64_t mat_half(int64_t n) { return ((n+7)/8)*4; }

AVX2 static void mat_sum_block(double *dst, const double *a, int64_t n,
                               int64_t h, int x, int y, int sign) {
    int64_t ri = x/2*h, ci = x%2*h, rj = y/2*h, cj = y%2*h;
    int64_t width = n-h;
    for (int64_t i=0; i<h; ++i) {
        int64_t j=0;
        if (i<width) {
            const double *u=a+(ri+i)*n+ci, *v=a+(rj+i)*n+cj;
            if (sign==0) {
                for (;j+4<=width;j+=4) _mm256_storeu_pd(dst+j,_mm256_loadu_pd(u+j));
            } else if (sign>0) {
                for (;j+4<=width;j+=4)
                    _mm256_storeu_pd(dst+j,_mm256_add_pd(_mm256_loadu_pd(u+j),_mm256_loadu_pd(v+j)));
            } else {
                for (;j+4<=width;j+=4)
                    _mm256_storeu_pd(dst+j,_mm256_sub_pd(_mm256_loadu_pd(u+j),_mm256_loadu_pd(v+j)));
            }
        }
        for (;j<h;++j) {
            double u=ri+i<n && ci+j<n ? a[(ri+i)*n+ci+j] : 0;
            double v=rj+i<n && cj+j<n ? a[(rj+i)*n+cj+j] : 0;
            dst[j]=sign==0 ? u : sign>0 ? u+v : u-v;
        }
        dst+=h;
    }
}

static const int mat_params[7][6] = {
    {0,3,1,0,3,1}, {2,3,1,0,0,0}, {0,0,0,1,3,-1}, {3,3,0,2,0,-1},
    {0,1,1,3,3,0}, {2,0,-1,0,1,1}, {1,3,-1,2,3,1}
};

static const char *mat_quadrant(const double *a, int64_t n, int64_t h, int q) {
    return (const char *)(a+q/2*h*n+q%2*h);
}

/* For exact halves, form block sums directly in the packed panels.
   Both the leaf dimension and MAT_KC are multiples of four. */
static void mat_direct(double *out, int64_t h, const double *a, const double *b,
                       int t, unsigned char *scratch) {
    const int *p=mat_params[t];
    int64_t n=h*2;
    mat_product(out,h,h,h,h,mat_quadrant(a,n,h,p[0]),mat_quadrant(b,n,h,p[3]),1,scratch,
                mat_quadrant(a,n,h,p[1]),mat_quadrant(b,n,h,p[4]),p[2],p[5],n,n);
}

static void mat_pair(double *x, double *y, const double *a, const double *b,
                     int64_t n, int64_t h, int t) {
    const int *p=mat_params[t];
    mat_sum_block(x,a,n,h,p[0],p[1],p[2]);
    mat_sum_block(y,b,n,h,p[3],p[4],p[5]);
}

AVX2 static void mat_combine(double *c, const double *p, int64_t n, int64_t h) {
    int64_t size=h*h;
    for (int64_t i=0; i<h; ++i) {
        int64_t j=0;
        if (i<n-h) {
            for (;j+4<=n-h; j+=4) {
                const double *q=p+i*h+j;
                __m256d a=_mm256_loadu_pd(q), b=_mm256_loadu_pd(q+size);
                __m256d d=_mm256_loadu_pd(q+2*size), e=_mm256_loadu_pd(q+3*size);
                __m256d f=_mm256_loadu_pd(q+4*size), g=_mm256_loadu_pd(q+5*size);
                __m256d k=_mm256_loadu_pd(q+6*size);
                _mm256_storeu_pd(c+i*n+j,_mm256_add_pd(_mm256_add_pd(a,e),_mm256_sub_pd(k,f)));
                _mm256_storeu_pd(c+i*n+j+h,_mm256_add_pd(d,f));
                _mm256_storeu_pd(c+(i+h)*n+j,_mm256_add_pd(b,e));
                _mm256_storeu_pd(c+(i+h)*n+j+h,_mm256_add_pd(_mm256_sub_pd(a,b),_mm256_add_pd(d,g)));
            }
        }
        for (;j<h; ++j) {
            const double *q=p+i*h+j;
            c[i*n+j]=(q[0]+q[3*size])+(q[6*size]-q[4*size]);
            if (j<n-h) c[i*n+j+h]=q[2*size]+q[4*size];
            if (i<n-h) {
                c[(i+h)*n+j]=q[size]+q[3*size];
                if (j<n-h) c[(i+h)*n+j+h]=(q[0]-q[size])+(q[2*size]+q[5*size]);
            }
        }
    }
}

/* Reassociation must not manufacture infinities when the ordered
   product is finite. With at most two levels a leaf input grows by
   at most 4, a dot by less than 2^13, and reconstruction by at most 16.
   Reject extreme exponents and nonfinite inputs before addition. */
AVX2 static int mat_moderate(const char *a, int64_t count) {
    const __m256i magnitude=_mm256_set1_epi64x(INT64_MAX);
    const __m256i bound=_mm256_set1_epi64x((int64_t)(1023+490)<<52);
    int64_t i=0;
    for (;i+4<=count;i+=4) {
        __m256i v=_mm256_loadu_si256((const __m256i *)(a+8*i));
        __m256i high=_mm256_cmpgt_epi64(_mm256_and_si256(v,magnitude),bound);
        if (!_mm256_testz_si256(high,high)) return 0;
    }
    for (;i<count;++i) if (!(__builtin_fabs(mat_read(a,i))<=0x1p490)) return 0;
    return 1;
}

static void mat_seven(double *c, int64_t n, const double *a, const double *b) {
    int64_t h=mat_half(n), l=h>=672 ? mat_half(h) : 0;
    double *x=fast_rt_alloc(8*9*(h*h+l*l)), *y=x+h*h, *p=y+h*h;
    double *u=p+7*h*h, *v=u+l*l, *r=v+l*l;
    int64_t leaf=l ? l : h;
    unsigned char *scratch=mat_scratch(leaf,leaf,leaf);
    for (int i=0; i<7; ++i) {
        if (!l && n==2*h) {
            mat_direct(p+i*h*h,h,a,b,i,scratch);
            continue;
        }
        mat_pair(x,y,a,b,n,h,i);
        double *out=p+i*h*h;
        if (l) {
            for (int j=0; j<7; ++j) {
                if (h==2*l) {
                    mat_direct(r+j*l*l,l,x,y,j,scratch);
                    continue;
                }
                mat_pair(u,v,x,y,h,l,j);
                mat_tiles(r+j*l*l,l,l,l,l,(const char *)u,(const char *)v,1,scratch);
            }
            mat_combine(out,r,h,l);
        } else mat_tiles(out,h,h,h,h,(const char *)x,(const char *)y,1,scratch);
    }
    mat_combine(c,p,n,h);
}

AVX2_FMA static double mat_fused_dot(const char *a, const char *b, int64_t k, int64_t n) {
    __m128d z = _mm_setzero_pd();
    for (int64_t t=0; t<k; ++t)
        z = _mm_fmadd_sd(_mm_set_sd(mat_read(a, t)), _mm_set_sd(mat_read(b, t*n)), z);
    return _mm_cvtsd_f64(z);
}
#endif

/* Specialize the complete loop nest. A fixed interleave count keeps
   the partial sums in vector registers across the inner dimension.
   Align each entry so nearby functions cannot shift its hot loops
   across 64-byte instruction cache lines. */
#ifdef __clang__
#define MAT_STRICT _Pragma("clang fp contract(off)")
#define MAT_UNROLL _Pragma("clang loop unroll(full)")
#else
#define MAT_STRICT
#define MAT_UNROLL
#endif
#ifdef FASTHS_REDUCTION_HINTS
#define MAT_HINT4  _Pragma("clang loop vectorize_width(2) interleave_count(2)")
#define MAT_HINT8  _Pragma("clang loop vectorize_width(2) interleave_count(4)")
#define MAT_HINT16 _Pragma("clang loop vectorize_width(2) interleave_count(8)")
#else
#define MAT_HINT4
#define MAT_HINT8
#define MAT_HINT16
#endif
#define ORDERED_ROWS(NAME, WIDTH, HINT) \
static __attribute__((aligned(64))) void NAME(char *c, const char *a, const char *b, \
                 int64_t first, int64_t m, int64_t k, int64_t n) { \
    MAT_STRICT \
    enum { MR = 4, NR = WIDTH, KC = 64 }; \
    for (int64_t i = first; i < m; i += MR) { \
        int64_t height = m-i < MR ? m-i : MR; \
        int64_t j = 0; \
        for (; j+NR <= n; j += NR) { \
            for (int64_t r = 0; r < height; ++r) { \
                double sums[NR] = {0}; \
                for (int64_t base = 0; base < k; base += KC) { \
                    int64_t end = k-base < KC ? k : base+KC; \
                    for (int64_t t = base; t < end; ++t) { \
                        double left = mat_read(a, (i+r)*k+t); \
                        HINT \
                        for (int64_t q = 0; q < NR; ++q) \
                            sums[q] += left * mat_read(b, t*n+j+q); \
                    } \
                } \
                MAT_UNROLL \
                for (int64_t q = 0; q < NR; ++q) \
                    mat_write(c, (i+r)*n+j+q, sums[q]); \
            } \
        } \
        for (int64_t r = 0; r < height; ++r) { \
            for (int64_t q = j; q < n; ++q) { \
                double sum = 0; \
                for (int64_t t = 0; t < k; ++t) \
                    sum += mat_read(a, (i+r)*k+t) * mat_read(b, t*n+q); \
                mat_write(c, (i+r)*n+q, sum); \
            } \
        } \
    } \
}
ORDERED_ROWS(mat_ordered4, 4, MAT_HINT4)
ORDERED_ROWS(mat_ordered8, 8, MAT_HINT8)
ORDERED_ROWS(mat_ordered16, 16, MAT_HINT16)
#undef ORDERED_ROWS
#undef MAT_STRICT
#undef MAT_UNROLL
#undef MAT_HINT4
#undef MAT_HINT8
#undef MAT_HINT16

/* On short rows prefer a four-column tile over a long scalar suffix.
   Use wider panels only if they introduce no extra scalar columns. */
static inline __attribute__((always_inline))
void mat_ordered_rows(char *c, const char *a, const char *b,
                             int64_t first, int64_t m, int64_t k, int64_t n) {
    if (n < 16 && n%8 >= 4)
        mat_ordered4(c, a, b, first, m, k, n);
    else if (n >= 16 && n%16 < 8 && k >= 16)
        mat_ordered16(c, a, b, first, m, k, n);
    else
        mat_ordered8(c, a, b, first, m, k, n);
}

void fast_rt_matmul_f64(FastStr *out, int64_t mode, int64_t m, int64_t k, int64_t n,
                        const char *a, int64_t al, const char *b, int64_t bl) {
#ifdef __clang__
#pragma clang fp contract(off)
#endif
    if ((mode < 0 || mode > 2) || al != mat_bytes(m,k) || bl != mat_bytes(k,n))
        fast_rt_panic("invalid matrix arguments");
    int64_t size = mat_bytes(m,n);
    out->len = size;
    out->ptr = "";
    if (!size) return;
    char *c = fast_rt_alloc(size);
    out->ptr = c;
    int64_t rows = 0;
    int fused = 0;
#ifdef FASTHS_AVX2
    int features = simd_features();
    fused = mode && features == 3;
    if (mode==2 && fused && m==k && k==n && n>=896 && n<=4096 &&
        !(((uintptr_t)a | (uintptr_t)b) & 7) &&
        mat_moderate(a,n*n) && mat_moderate(b,n*n)) {
        mat_seven((double *)c,n,(const double *)a,(const double *)b);
        return;
    }
    if (features >= 2 && k && m >= MAT_MR && n >= MAT_NR) {
        rows = m - m%MAT_MR;
        mat_tiles((double *)c, rows, k, n, n, a, b, fused, mat_scratch(rows,k,n));
    }
#endif
    if (!fused && rows < m && k >= 4 && n >= 4) {
        mat_ordered_rows(c, a, b, rows, m, k, n);
        return;
    }
    for (int64_t i=rows; i<m; ++i) {
        for (int64_t j=0; j<n; ++j) {
            double s = 0;
#ifdef FASTHS_AVX2
            if (fused && k) s = mat_fused_dot(a+8*i*k, b+8*j, k, n);
            else
#endif
            for (int64_t t=0; t<k; ++t)
                s += mat_read(a,i*k+t)*mat_read(b,t*n+j);
            mat_write(c, i*n+j, s);
        }
    }
}

#ifdef FASTHS_AVX2
/* A and V are both column-major in this private workspace. Operate on
   disjoint column pairs. Scalar tails have no padding requirements. */
AVX2_FMA static inline __attribute__((always_inline))
double jacobi_dot(const double *x, const double *y, int64_t n) {
    __m256d a=_mm256_setzero_pd(), b=a, c=a, d=a;
    int64_t i=0;
    for (; i+16<=n; i+=16) {
        a=_mm256_fmadd_pd(_mm256_loadu_pd(x+i),_mm256_loadu_pd(y+i),a);
        b=_mm256_fmadd_pd(_mm256_loadu_pd(x+i+4),_mm256_loadu_pd(y+i+4),b);
        c=_mm256_fmadd_pd(_mm256_loadu_pd(x+i+8),_mm256_loadu_pd(y+i+8),c);
        d=_mm256_fmadd_pd(_mm256_loadu_pd(x+i+12),_mm256_loadu_pd(y+i+12),d);
    }
    a=_mm256_add_pd(_mm256_add_pd(a,b),_mm256_add_pd(c,d));
    for (; i+4<=n; i+=4)
        a=_mm256_fmadd_pd(_mm256_loadu_pd(x+i),_mm256_loadu_pd(y+i),a);
    __m128d pair=_mm_add_pd(_mm256_castpd256_pd128(a),_mm256_extractf128_pd(a,1));
    double z=_mm_cvtsd_f64(_mm_add_sd(pair,_mm_unpackhi_pd(pair,pair)));
    for (; i<n; ++i) z+=x[i]*y[i];
    return z;
}

AVX2_FMA static inline __attribute__((always_inline))
void jacobi_turn(double *x, double *y, int64_t n, double c, double s) {
    int64_t i=0;
    __m256d co=_mm256_set1_pd(c), si=_mm256_set1_pd(s);
    _Pragma("clang loop unroll_count(4)")
    for (; i+4<=n; i+=4) {
        __m256d u=_mm256_loadu_pd(x+i), v=_mm256_loadu_pd(y+i);
        _mm256_storeu_pd(x+i,_mm256_fmsub_pd(co,u,_mm256_mul_pd(si,v)));
        _mm256_storeu_pd(y+i,_mm256_fmadd_pd(si,u,_mm256_mul_pd(co,v)));
    }
    for (; i<n; ++i) {
        double u=x[i], v=y[i];
        x[i]=c*u-s*v;
        y[i]=s*u+c*v;
    }
}

AVX2_FMA static inline __attribute__((always_inline)) double jacobi_root(double x) {
    return _mm_cvtsd_f64(_mm_sqrt_sd(_mm_setzero_pd(),_mm_set_sd(x)));
}

/* Build a starting orthogonal basis from a symmetric eigenproblem for
   moderately sized inputs. Neither eigenvalues nor squared singular
   values from the Gram matrix are returned as results. Re-project the
   original data and run the same one-sided convergence check. */
AVX2_FMA static inline __attribute__((always_inline))
void jacobi_axpy(double *dst, const double *x, double a, int64_t n) {
    __m256d w=_mm256_set1_pd(a);
    int64_t j=0;
    for (; j+4<=n; j+=4)
        _mm256_storeu_pd(dst+j,_mm256_fmadd_pd(w,_mm256_loadu_pd(x+j),_mm256_loadu_pd(dst+j)));
    for (; j<n; ++j) dst[j]+=a*x[j];
}

AVX2_FMA static int jacobi_basis(double *a, double *v, double *d, int64_t m, int64_t n,
                                const char *input) {
    double *g=fast_rt_alloc(8*(n*n+3*n));
    double *u=g+n*n, *w=u+n, *e=w+n;
    /* Use tiled GEMM for both A^T A and V^T A^T. Since m>=n the
       shared scratch fits either orientation. Tiles require full rows. */
    unsigned char *scratch=n>=48 && n%MAT_MR==0 ? mat_scratch(n,m,m) : 0;
    if (scratch) mat_tiles(g,n,m,n,n,(const char *)a,input,1,scratch);
    double scale=0;
    for (int64_t i=0; i<n; ++i) {
        if (!scratch)
            for (int64_t j=0; j<=i; ++j)
                g[i*n+j]=g[j*n+i]=jacobi_dot(a+i*m,a+j*m,m);
        if (!(g[i*n+i]>1e-50 && g[i*n+i]<1e50)) return 0;
        if (scale<g[i*n+i]) scale=g[i*n+i];
    }
    /* H = I - u u^T, with u^T u = 2. Apply H G H by a symmetric
       rank-two update, and H V^T by an outer product. */
    for (int64_t k=0; k<n-2; ++k) {
        int64_t b=k+1, size=n-b;
        d[k]=g[k*n+k];
        const double *r=g+k*n+b;
        double len=jacobi_root(jacobi_dot(r,r,size));
        if (len==0) { e[k]=0; continue; }
        if (!(len>1e-100 && len<1e100)) return 0;
        double alpha=r[0]<0 ? len : -len;
        e[k]=alpha;
        double factor=1/jacobi_root(len*(len+__builtin_fabs(r[0])));
        for (int64_t i=0; i<size; ++i) u[i]=r[i]*factor;
        u[0]-=alpha*factor;
        for (int64_t i=0; i<size; ++i) w[i]=jacobi_dot(g+(b+i)*n+b,u,size);
        jacobi_axpy(w,u,-0.5*jacobi_dot(u,w,size),size);
        for (int64_t i=0; i<size; ++i) {
            double *row=g+(b+i)*n+b;
            __m256d a1=_mm256_set1_pd(-u[i]), a2=_mm256_set1_pd(-w[i]);
            int64_t j=0;
            for (; j+4<=size; j+=4) {
                __m256d z=_mm256_fmadd_pd(a1,_mm256_loadu_pd(w+j),_mm256_loadu_pd(row+j));
                _mm256_storeu_pd(row+j,_mm256_fmadd_pd(a2,_mm256_loadu_pd(u+j),z));
            }
            for (; j<size; ++j) row[j]=(row[j]-u[i]*w[j])-w[i]*u[j];
        }
        for (int64_t j=0; j<n; ++j) w[j]=0;
        for (int64_t i=0; i<size; ++i) jacobi_axpy(w,v+(b+i)*n,u[i],n);
        for (int64_t i=0; i<size; ++i) jacobi_axpy(v+(b+i)*n,w,-u[i],n);
    }
    d[n-2]=g[(n-2)*n+n-2];
    d[n-1]=g[n*n-1];
    e[n-2]=g[(n-2)*n+n-1];
    e[n-1]=0;
    /* Implicitly shifted QL on the tridiagonal. Deflate small
       off-diagonals and bound iterations for clustered spectra. */
    for (int64_t l=0; l<n; ++l) {
        int iterations=0;
        for (;;) {
            int64_t end=l;
            while (end<n-1 && __builtin_fabs(e[end])>
                   0x1p-52*(__builtin_fabs(d[end])+__builtin_fabs(d[end+1]))) ++end;
            if (end==l) break;
            if (++iterations>32) return 0;
            double t=(d[l+1]-d[l])/(2*e[l]);
            double root=jacobi_root(t*t+1);
            double z=d[end]-d[l]+e[l]/(t<0 ? t-root : t+root);
            double s=1, c=1, shift=0;
            for (int64_t i=end-1; i>=l; --i) {
                double f=s*e[i], h=c*e[i];
                double radius=jacobi_root(f*f+z*z);
                if (!(radius>1e-100 && radius<1e100)) return 0;
                e[i+1]=radius;
                s=f/radius;
                c=z/radius;
                double diag=d[i+1]-shift;
                double change=(d[i]-diag)*s+2*c*h;
                shift=s*change;
                d[i+1]=diag+shift;
                z=c*change-h;
                jacobi_turn(v+i*n,v+(i+1)*n,n,c,s);
            }
            d[l]-=shift;
            e[l]=z;
            e[end]=0;
        }
        if (!(d[l]>1e-14*scale)) return 0;
    }
    /* Quantities from the squared system serve only as hints. Reject
       loss of orthogonality and use the scaled fallback on rank loss. */
    for (int64_t i=0; i<n; ++i) {
        for (int64_t j=0; j<=i; ++j) {
            double x=jacobi_dot(v+i*n,v+j*n,n)-(i==j);
            if (!(__builtin_fabs(x)<1e-12)) return 0;
        }
    }
    double *copy=fast_rt_alloc(8*m*n);
    if (scratch) {
        mat_tiles(copy,n,n,m,m,(const char *)v,(const char *)a,1,scratch);
        for (int64_t i=0; i<m*n; ++i) a[i]=copy[i];
        return 1;
    }
    for (int64_t i=0; i<m*n; ++i) copy[i]=a[i];
    for (int64_t i=0; i<n; ++i) {
        double *row=a+i*m;
        for (int64_t j=0; j<m; ++j) row[j]=0;
        for (int64_t j=0; j<n; ++j) jacobi_axpy(row,copy+j*m,v[i*n+j],m);
    }
    return 1;
}

/* The scaled FastHs implementation handles rank loss and extreme range.
   Refresh the diagonal at every sweep, including the convergence check. */
AVX2_FMA static int jacobi_sweeps(double *a, double *v, double *diag, int64_t m,
                                  int64_t n, double eps, int64_t left, const char *input) {
    if (left>=8 && n>=16 && n<=256 && m<=4096 &&
        !jacobi_basis(a,v,diag,m,n,input)) return 0;
    for (;;) {
        for (int64_t p=0; p<n; ++p) {
            diag[p]=jacobi_dot(a+p*m,a+p*m,m);
            if (!(diag[p]>=1e-100 && diag[p]<=1e100)) return 0;
        }
        int changed=0;
        for (int64_t p=0; p<n-1; ++p) {
            for (int64_t q=p+1; q<n; ++q) {
                double x=diag[p], y=diag[q], g=jacobi_dot(a+p*m,a+q*m,m);
                if (g*g<=(eps*eps)*(x*y)) continue;
                if (!left) return 0;
                double delta=y-x, twice=2*g;
                double r=jacobi_root(delta*delta+twice*twice);
                double t=twice/(delta<0 ? delta-r : delta+r);
                double u=x-t*g, w=y+t*g;
                /* Recomputing a severely cancelled norm in scaled
                   arithmetic is safer than iterating on a rounded zero. */
                if (!(u>=1e-100 && u<=1e100 && w>=1e-100 && w<=1e100 &&
                      u>=1e-10*x && w>=1e-10*y)) return 0;
                diag[p]=u;
                diag[q]=w;
                double c=1/jacobi_root(1+t*t), s=t*c;
                jacobi_turn(a+p*m,a+q*m,m,c,s);
                jacobi_turn(v+p*n,v+q*n,n,c,s);
                changed=1;
            }
        }
        if (!changed) return 1;
        --left;
    }
}
#endif

/* Empty result requests the portable path. The input stays immutable.
   On success the result comprises the transposes of A*V and V. */
void fast_rt_jacobi_f64(FastStr *out, int64_t m, int64_t n, int64_t bits,
                         int64_t sweeps, const char *input, int64_t len) {
    out->len=0;
    out->ptr="";
    if (len!=mat_bytes(m,n)) fast_rt_panic("invalid Jacobi extent");
#ifdef FASTHS_AVX2
    union { int64_t bits; double x; } eps={.bits=bits};
    if (m<n || n<2 || sweeps<0 || !(eps.x>=1e-15 && eps.x<1) ||
        simd_features()!=3 || n>(INT64_MAX-len)/8/n) return;
    int64_t bytes=len+8*n*n;
    double *a=fast_rt_alloc(bytes), *v=a+m*n;
    for (int64_t j=0; j<n; ++j) {
        for (int64_t i=0; i<m; ++i) a[j*m+i]=mat_read(input,i*n+j);
        for (int64_t i=0; i<n; ++i) v[j*n+i]=(double)(i==j);
    }
    if (jacobi_sweeps(a,v,fast_rt_alloc(n*8),m,n,eps.x,sweeps,input)) {
        out->ptr=(char *)a;
        out->len=bytes;
    }
#endif
}
