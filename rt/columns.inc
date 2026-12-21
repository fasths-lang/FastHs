/* A checked record template supplied by Data.Aeson. Literal spans are
   compared in full. Variable slots consume exactly one JSON number or a
   validated ASCII string. Return an empty result on any mismatch; the
   library then starts again with the general UTF-8 and escape parser. */
#if defined(__SIZEOF_INT128__) && defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__
#define COL_INLINE static inline __attribute__((always_inline))
typedef const unsigned char *ColPtr;
typedef struct {
    ColPtr literal;
    int64_t length, column;
} ColSlot;

COL_INLINE uint64_t col_word(ColPtr p) {
    uint64_t x;
    __builtin_memcpy(&x, p, 8);
    return x;
}

COL_INLINE int col_literal(ColPtr p, ColPtr q, int64_t n) {
    while (n >= 16) {
        if ((col_word(p)^col_word(q)) | (col_word(p+8)^col_word(q+8))) return 0;
        p += 16; q += 16; n -= 16;
    }
    if (n >= 8) return col_word(p) == col_word(q) && col_word(p+n-8) == col_word(q+n-8);
    for (int i=0; i<n; ++i) if (p[i] != q[i]) return 0;
    return 1;
}

COL_INLINE ColPtr col_space(ColPtr p, ColPtr end) {
    while (p < end && (*p==' ' || *p=='\n' || *p=='\r' || *p=='\t')) ++p;
    return p;
}

COL_INLINE ColPtr col_string(ColPtr p, ColPtr end) {
    if (p == end || *p++ != '"') return 0;
#if defined(FASTHS_AVX2)
    /* SSE2 is part of x86-64. Signed comparison rejects high bytes. */
    while (end-p >= 16) {
        __m128i x = _mm_loadu_si128((const __m128i *)p);
        __m128i special = _mm_or_si128(_mm_cmplt_epi8(x,_mm_set1_epi8(32)),
                                       _mm_cmpeq_epi8(x,_mm_set1_epi8('\\')));
        unsigned mask = _mm_movemask_epi8(_mm_or_si128(special, _mm_cmpeq_epi8(x,_mm_set1_epi8('"'))));
        if (mask) {
            p += __builtin_ctz(mask);
            return *p == '"' ? p+1 : 0;
        }
        p += 16;
    }
#endif
    for (; p<end; ++p) {
        if (*p=='"') return p+1;
        if (*p<32 || *p>=128 || *p=='\\') return 0;
    }
    return 0;
}

COL_INLINE int col_digit(unsigned c) { return c-'0' < 10; }

/* Collapse eight binary digits per word. Subtraction from the lower
   valid prefix cannot borrow into that prefix from the high bytes. */
COL_INLINE uint64_t col_eight(uint64_t w) {
    w = (10*w + (w >> 8)) & UINT64_C(0x00ff00ff00ff00ff);
    w = (100*w + (w >> 16)) & UINT64_C(0x0000ffff0000ffff);
    return (w & 0xffff) * 10000 + (w >> 32);
}

/* Scan once, including the JSON-only leading-zero rule. Conversion
   shares fp_cached's interval test and the exact decimal fallback. */
COL_INLINE ColPtr col_number(ColPtr p, ColPtr end, double *value) {
    ColPtr begin = p;
    int negative = p < end && *p == '-';
    p += negative;
    if (p == end || !col_digit(*p)) return 0;
    ColPtr whole = p;
    uint64_t m = *p++ - '0';
    if (m) while (p < end && col_digit(*p)) m = 10*m + (*p++ - '0');
    else if (p < end && col_digit(*p)) return 0;
    int64_t digits = p-whole, frac = 0;
    if (p < end && *p == '.') {
        ColPtr start = ++p;
#if defined(FASTHS_AVX2)
        if (end-p >= 16) {
            /* The ten ASCII digits become -128..-119 after adding 80. */
            __m128i x = _mm_loadu_si128((const __m128i *)p);
            __m128i stop = _mm_cmpgt_epi8(_mm_add_epi8(x,_mm_set1_epi8(80)), _mm_set1_epi8(-119));
            unsigned run = __builtin_ctz(65536u | (unsigned)_mm_movemask_epi8(stop));
            if (run > 8) {
                uint64_t a = col_word(p) - UINT64_C(0x3030303030303030);
                uint64_t b = col_word(p+8) - UINT64_C(0x3030303030303030);
                m = (m*100000000 + col_eight(a))*fp_tens[run-8] + col_eight(b << (8*(16-run)));
                p += run;
            }
        }
#endif
        while (p < end && col_digit(*p)) m = m*10 + (*p++ - '0');
        frac = p-start;
        if (!frac) return 0;
    }
    int power = 0;
    if (p < end && (*p == 'e' || *p == 'E')) {
        ++p;
        int neg = p < end && *p == '-';
        if (neg || (p < end && *p == '+')) ++p;
        if (p == end || !col_digit(*p)) return 0;
        do {
            if (power < 1000) power = 10*power + (*p-'0');
            ++p;
        } while (p < end && col_digit(*p));
        if (neg) power = -power;
    }
    Float64 v;
    if (digits+frac <= 19 && fp_cached(m, power-(int)frac, &binary64, &v.bits))
        v.bits |= (uint64_t)negative << 63;
    else v.bits = (uint64_t)fast_rt_decimal_bits(64, (const char *)begin, p-begin);
    *value = v.value;
    return p;
}
#undef COL_INLINE
#endif

void fast_rt_json_columns(FastStr *out, const char *plan, int64_t len, const char *sample,
                          int64_t size, const char *text, int64_t bytes) {
    out->len = 0;
    out->ptr = "";
#if defined(__SIZEOF_INT128__) && defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__
    if (len <= 0 || len%24 || len > 32*24 || size <= 0 || bytes < size) return;
    ColSlot slots[32];
    double sums[16];
    int count = (int)(len/24), columns = 0;
    int64_t pos = 0;
    unsigned mask = 0;
    for (int i=0; i<count; ++i, plan+=24) {
        int64_t off = (int64_t)col_word((ColPtr)plan);
        int64_t span = (int64_t)col_word((ColPtr)(plan+8));
        int64_t col = (int64_t)col_word((ColPtr)(plan+16));
        if (col < -1 || col >= 16 || off < pos || off >= size || span <= 0 || span > size-off) return;
        if (col >= 0) {
            if (mask & (1u<<col)) return;
            mask |= 1u<<col;
            sums[col] = 0;
            ++columns;
        }
        slots[i] = (ColSlot){(ColPtr)sample+pos, off-pos, col};
        pos = off+span;
    }
    if (!columns || mask != (1u<<columns)-1 || pos == size) return;
    ColPtr p = (ColPtr)text, end = p+bytes;
    int64_t rows = 0;
    for (;;) {
        for (int i=0; i<count; ++i) {
            int64_t n = slots[i].length, col = slots[i].column;
            if (end-p < n || !col_literal(p,slots[i].literal,n)) return;
            p += n;
            if (col < 0) p = col_string(p,end);
            else {
                double x;
                p = col_number(p,end,&x);
                if (p) sums[col] += x;
            }
            if (!p) return;
        }
        if (end-p < size-pos || !col_literal(p,(ColPtr)sample+pos,size-pos)) return;
        ++rows;
        p = col_space(p+(size-pos),end);
        if (p == end) return;
        if (*p == ']') break;
        if (*p != ',') return;
        p = col_space(p+1,end);
    }
    int64_t length = 16 + 8*columns;
    char *data = fast_rt_alloc(length);
    int64_t consumed = p-(ColPtr)text;
    __builtin_memcpy(data, &consumed, 8);
    __builtin_memcpy(data+8, &rows, 8);
    for (int i=0; i<columns; ++i) __builtin_memcpy(data+16+8*i, &sums[i], 8);
    out->ptr = data;
    out->len = length;
#else
    (void)plan; (void)len; (void)sample; (void)size; (void)text; (void)bytes;
#endif
}
