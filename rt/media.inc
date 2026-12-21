/* Packed media operations. All reads needed by a pixel, a sample or an
   XYZ lane group precede writes to that group. Exact aliases are valid.
   Partial overlap is rejected before the first write. */
#ifdef FASTHS_AVX2
AVX2 static inline __attribute__((always_inline))
__m256i media_product(__m256i x, __m256i y) {
    __m256i p = _mm256_mullo_epi16(x,y);
    return _mm256_mulhi_epu16(_mm256_add_epi16(p,_mm256_set1_epi16(128)),
                              _mm256_set1_epi16(257));
}

/* Scale two channels at once in 16-bit lanes. For a straight source,
   multiplying its alpha by 255 preserves that byte exactly. */
AVX2 static inline __attribute__((always_inline))
__m256i media_scale(__m256i pixels, __m256i w, int keep_alpha) {
    __m256i wa=keep_alpha ? _mm256_or_si256(w,_mm256_set1_epi32(0x00ff0000)) : w;
    __m256i rb=media_product(_mm256_and_si256(pixels,_mm256_set1_epi16(255)),w);
    __m256i ga=media_product(_mm256_srli_epi16(pixels,8),wa);
    return _mm256_or_si256(rb,_mm256_slli_epi16(ga,8));
}

/* over = 0 premultiplies, 1 composites premultiplied inputs, 2 also
   premultiplies the source in registers. Both products round separately. */
AVX2 static inline __attribute__((always_inline))
void media_eight(char *out, const char *a, const char *b, int64_t i, int over) {
    const __m256i shuffle = _mm256_setr_epi8(
        3,-1,3,-1,7,-1,7,-1,11,-1,11,-1,15,-1,15,-1,
        3,-1,3,-1,7,-1,7,-1,11,-1,11,-1,15,-1,15,-1);
    __m256i src=_mm256_loadu_si256((const __m256i *)(a+i));
    __m256i alpha=_mm256_shuffle_epi8(src,shuffle);
    if (over!=1) src=media_scale(src,alpha,1);
    if (over) {
        __m256i dst=_mm256_loadu_si256((const __m256i *)(b+i));
        __m256i inv=_mm256_xor_si256(alpha,_mm256_set1_epi16(255));
        src=_mm256_adds_epu8(src,media_scale(dst,inv,0));
    }
    _mm256_storeu_si256((__m256i *)(out+i),src);
}

AVX2 static inline __attribute__((always_inline))
int64_t media_pixels(char *out, const char *a, const char *b, int64_t bytes, int over) {
    int64_t i=0;
    /* Fetch one line for each pair of vectors. The complete prefetched
       line must fit, even at the end of a borrowed file view. */
    for (; i<=bytes-576; i+=64) {
        __builtin_prefetch(a+i+512);
        if (over) __builtin_prefetch(b+i+512);
        media_eight(out,a,b,i,over);
        media_eight(out,a,b,i+32,over);
    }
    for (; i<=bytes-32; i+=32) media_eight(out,a,b,i,over);
    return i;
}

/* Specialize outside the loop even when runtime inlining is disabled. */
AVX2 static int64_t media_premultiply(char *out, const char *a, int64_t bytes) {
    return media_pixels(out,a,NULL,bytes,0);
}

AVX2 static int64_t media_over(char *out, const char *a, const char *b, int64_t bytes) {
    return media_pixels(out,a,b,bytes,1);
}

AVX2 static int64_t media_over_straight(char *out, const char *a, const char *b, int64_t bytes) {
    return media_pixels(out,a,b,bytes,2);
}

AVX2 static inline __attribute__((always_inline))
int64_t media_mix_range(char *out, const char *a, const char *b, int64_t bytes) {
    int64_t i=0;
#pragma clang loop unroll_count(4)
    for (; i<=bytes-32; i+=32) {
        __m256i x=_mm256_loadu_si256((const __m256i *)(a+i));
        __m256i y=_mm256_loadu_si256((const __m256i *)(b+i));
        _mm256_storeu_si256((__m256i *)(out+i),_mm256_adds_epi16(x,y));
    }
    return i;
}

/* Keep the recently accessed suffix of a large stream hot. Both spans
   are whole vectors and disjoint, including for exact in-place mixes.
   The final partial vector stays with the scalar loop in media_run. */
AVX2 static int64_t media_mix(char *out, const char *a, const char *b, int64_t bytes) {
    const int64_t block=1<<20;
    if (bytes<2*block) return media_mix_range(out,a,b,bytes);
    int64_t end=bytes&~(int64_t)31, split=end-block;
    media_mix_range(out+split,a+split,b+split,block);
    media_mix_range(out,a,b,split);
    return end;
}

AVX2 static int64_t media_points(char *out, const char *a,
                                  const double *restrict matrix, int64_t n) {
#ifdef __clang__
#pragma clang fp contract(off)
#endif
    int64_t i=0;
#pragma clang loop unroll_count(2)
    for (; i<=n-4; i+=4) {
        /* One prefetch per cache line of each plane. Fetch destination
           lines too so the three stores do not stall on write allocation.
           The last lookahead covers eight doubles within the plane. */
        if (i<=n-264 && (i&4)==0) {
            _Pragma("clang loop unroll(full)")
            for (int j=0; j<3; ++j) __builtin_prefetch(a+8*(i+256+j*n));
            _Pragma("clang loop unroll(full)")
            for (int j=0; j<3; ++j) __builtin_prefetch(out+8*(i+256+j*n),1);
        }
        __m256d x=_mm256_loadu_pd((const double *)(a+8*i));
        __m256d y=_mm256_loadu_pd((const double *)(a+8*(i+n)));
        __m256d z=_mm256_loadu_pd((const double *)(a+8*(i+2*n)));
        _Pragma("clang loop unroll(full)")
        for (int j=0; j<3; ++j) {
            const double *p=matrix+4*j;
            __m256d v=_mm256_mul_pd(x,_mm256_broadcast_sd(p));
            v=_mm256_add_pd(v,_mm256_mul_pd(y,_mm256_broadcast_sd(p+1)));
            v=_mm256_add_pd(v,_mm256_mul_pd(z,_mm256_broadcast_sd(p+2)));
            _mm256_storeu_pd((double *)(out+8*(i+j*n)),_mm256_add_pd(v,_mm256_broadcast_sd(p+3)));
        }
    }
    return i;
}
#endif

static int media_sample(const char *a) {
    unsigned int u=(unsigned char)a[0]+256u*(unsigned char)a[1];
    return u<32768 ? (int)u : (int)u-65536;
}

static int media_valid(int64_t op, int64_t al, int64_t bl) {
    if (al<0 || bl<0) return 0;
    switch (op) {
    case 0: return al%4==0 && bl==0;
    case 1: return al%2==0 && al==bl;
    case 2: return al%24==0 && bl==96;
    case 3: case 5: return al%4==0 && al==bl;
    default: return 0;
    }
}

static void media_run(int64_t op, char *c, const char *a, int64_t al, const char *b) {
#ifdef __clang__
#pragma clang fp contract(off)
#endif
    int64_t i=0;
    if (op==0 || op==3 || op==5) {
#ifdef FASTHS_AVX2
        if (simd_features()>=2)
            i=op==5 ? media_over_straight(c,a,b,al) :
              op==3 ? media_over(c,a,b,al) : media_premultiply(c,a,al);
#endif
        for (;i<al;i+=4) {
            int alpha=(unsigned char)a[i+3];
            for (int j=0;j<4;++j) {
                int s=(unsigned char)a[i+j];
                if (op!=3 && j!=3) s=(s*alpha+127)/255;
                int v=op==0 ? s : s+((unsigned char)b[i+j]*(255-alpha)+127)/255;
                c[i+j]=(char)(v<255 ? v : 255);
            }
        }
    } else if (op==1) {
#ifdef FASTHS_AVX2
        if (simd_features()>=2) i=media_mix(c,a,b,al);
#endif
        for (;i<al;i+=2) {
            int s=media_sample(a+i)+media_sample(b+i);
            unsigned int v=(unsigned int)(s>32767 ? 32767 : s< -32768 ? -32768 : s);
            c[i]=(char)v;
            c[i+1]=(char)(v>>8);
        }
    } else {
        int64_t n=al/24;
        double m[12];
        for (int j=0;j<12;++j) m[j]=mat_read(b,j);
#ifdef FASTHS_AVX2
        if (simd_features()>=2) i=media_points(c,a,m,n);
#endif
        for (;i<n;++i) {
            double x=mat_read(a,i),y=mat_read(a,n+i),z=mat_read(a,2*n+i);
            for (int j=0;j<3;++j) {
                const double *p=m+4*j;
                mat_write(c,j*n+i,((p[0]*x+p[1]*y)+p[2]*z)+p[3]);
            }
        }
    }
}

void fast_rt_media_kernel(FastStr *out, int64_t op, const char *a, int64_t al,
                          const char *b, int64_t bl) {
    if (!media_valid(op,al,bl)) fast_rt_panic("invalid media kernel extent");
    out->len=al;
    out->ptr="";
    if (!al) return;
    char *c=fast_rt_alloc(al);
    media_run(op,c,a,al,b);
    out->ptr=c;
}

static int media_compatible(const char *dst, int64_t dl, const char *src, int64_t sl) {
    uintptr_t x=(uintptr_t)dst, y=(uintptr_t)src;
    if (!dl || !sl) return 1;
    if (x==y) return dl==sl;
    return x<y ? y-x >= (uint64_t)dl : x-y >= (uint64_t)sl;
}

/* Only the installed mutable buffer module can request these writes.
   Initialization clears all storage, then reports the offset to the
   first cache-line boundary. The caller reserves 63 bytes of padding. */
int64_t fast_rt_media_into(int64_t op, const char *dst, int64_t dl,
                           const char *a, int64_t al, const char *b, int64_t bl) {
    if (op==4) {
        if (dl<0 || al || bl) fast_rt_panic("invalid media buffer initialization");
        if (!dl) return 0;
        check_writable_str(dst,dl);
        /* Keep the freestanding runtime free of a libc memset import.
           Discover the SIMD level during buffer initialization. */
#ifdef FASTHS_AVX2
        (void)simd_features();
#endif
        int64_t i=0;
#if defined(__clang__)
        for (;i<=dl-16;i+=16) *(FastV16 *)(dst+i)=(FastV16){0};
#endif
        for (;i<dl;++i) ((char *)dst)[i]=0;
        return (0-(uintptr_t)dst)&63;
    }
    if (dl!=al || !media_valid(op,al,bl) ||
        !media_compatible(dst,dl,a,al) || !media_compatible(dst,dl,b,bl)) return 0;
    if (dl) {
        check_writable_str(dst,dl);
        media_run(op,(char *)dst,a,al,b);
    }
    return 1;
}
