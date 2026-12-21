/* Keep the C and LLVM views in rt/list.ll identical. data always addresses
   the logical head. A zero span denotes nil (NULL) or { element, tail }. */
typedef struct {
    char *data;
    int64_t span;
} FastList;

typedef struct {
    int64_t used, capacity, owner;
} ListArray;

/* Packed Int reductions. In either direction the view spans a contiguous
   range, and wrapping addition and signed min/max are order-independent.
   Four independent accumulators hide latency without expanding to eight
   chains. The benchmark overrides these constants independently. */
#ifndef FASTHS_SUM_INTERLEAVE
#define FASTHS_SUM_INTERLEAVE 4
#endif
#ifndef FASTHS_EXTREMA_INTERLEAVE
#define FASTHS_EXTREMA_INTERLEAVE 4
#endif

/* Sanitizer instrumentation can prevent vectorization. Keep the reductions
   instrumented and leave the transformation optional on those builds. */
#if defined(__clang__) && !defined(FAST_RT_TRACK)
#if !__has_feature(address_sanitizer) && !__has_feature(thread_sanitizer) && !__has_feature(memory_sanitizer) && !__has_feature(undefined_behavior_sanitizer)
#define FASTHS_REDUCTION_HINTS
#endif
#endif

static inline __attribute__((always_inline))
int64_t reduce_int(const int64_t *data, int64_t span, int64_t op) {
    if (op == 0) {
        uint64_t sum = 0;
#ifdef FASTHS_REDUCTION_HINTS
#pragma clang loop vectorize(enable) interleave_count(FASTHS_SUM_INTERLEAVE)
#endif
        for (int64_t i = 0; i < span; ++i) sum += (uint64_t)data[i];
        return (int64_t)sum;
    }
    if (op == 3) {
        uint64_t bits = 0;
#ifdef FASTHS_REDUCTION_HINTS
#pragma clang loop vectorize(enable) interleave_count(FASTHS_SUM_INTERLEAVE)
#endif
        for (int64_t i = 0; i < span; ++i) bits ^= (uint64_t)data[i];
        return (int64_t)bits;
    }
    if (op == 4) {
        uint64_t bits = 0;
#ifdef FASTHS_REDUCTION_HINTS
#pragma clang loop vectorize(enable) interleave_count(FASTHS_SUM_INTERLEAVE)
#endif
        for (int64_t i = 0; i < span; ++i) bits |= (uint64_t)data[i];
        return (int64_t)bits;
    }
    if (op == 5) {
        uint64_t bits = UINT64_MAX;
#ifdef FASTHS_REDUCTION_HINTS
#pragma clang loop vectorize(enable) interleave_count(FASTHS_SUM_INTERLEAVE)
#endif
        for (int64_t i = 0; i < span; ++i) bits &= (uint64_t)data[i];
        return (int64_t)bits;
    }
    int64_t best = data[0];
    if (op == 1) {
#ifdef FASTHS_REDUCTION_HINTS
#pragma clang loop vectorize(enable) interleave_count(FASTHS_EXTREMA_INTERLEAVE)
#endif
        for (int64_t i = 1; i < span; ++i) best = data[i] < best ? data[i] : best;
    } else {
#ifdef FASTHS_REDUCTION_HINTS
#pragma clang loop vectorize(enable) interleave_count(FASTHS_EXTREMA_INTERLEAVE)
#endif
        for (int64_t i = 1; i < span; ++i) best = data[i] > best ? data[i] : best;
    }
    return best;
}

static FastList cons_tail(FastList xs, size_t stride) {
    size_t offset = (stride + 7u) & ~(size_t)7u;
    return *(const FastList *)(xs.data + offset);
}

static inline __attribute__((always_inline)) int64_t list_count(FastList xs, size_t stride) {
    if (__builtin_expect(xs.span != 0, 1)) {
        int64_t n = xs.span >> 1;
        return n < 0 ? -n : n;
    }
    int64_t linked = 0;
    while (xs.data && xs.span == 0) {
        linked++;
        xs = cons_tail(xs, stride);
    }
    int64_t n = xs.span >> 1;
    return linked + (n < 0 ? -n : n);
}

static inline __attribute__((always_inline)) char *list_storage(int64_t capacity, size_t stride) {
    if (__builtin_expect(capacity < 1 || capacity > INT64_MAX / 2 || !stride, 0))
        fast_rt_panic("region capacity exceeded");
    size_t bytes;
    if (__builtin_expect((uint64_t)capacity <= 0x10000000ULL && stride <= 0x100000ULL, 1)) {
        bytes = sizeof(ListArray) + (size_t)capacity * stride;
    } else {
        if ((uint64_t)capacity > (INT64_MAX - sizeof(ListArray)) / stride)
            fast_rt_panic("region capacity exceeded");
        bytes = sizeof(ListArray) + (size_t)capacity * stride;
    }
    ListArray *a = (ListArray *)fast_alloc_inline((int64_t)bytes);
    a->capacity = capacity;
    a->owner = fast_rt_region_depth;
    return (char *)(a + 1);
}

static inline __attribute__((always_inline)) void copy_list_8(int64_t *d, FastList xs) {
    if (__builtin_expect(xs.span > 0, 1)) {
        int64_t n = xs.span >> 1;
        const int64_t *s = (const int64_t *)xs.data;
        for (int64_t i = 0; i < n; i++) d[i] = s[i];
        return;
    }
    while (xs.data && xs.span == 0) {
        *d++ = *(const int64_t *)xs.data;
        xs = *(const FastList *)(xs.data + 8u);
    }
    int64_t n = xs.span >> 1;
    if (n > 0) {
        const int64_t *s = (const int64_t *)xs.data;
        for (int64_t i = 0; i < n; i++) d[i] = s[i];
    } else if (n < 0) {
        int64_t cnt = -n;
        const int64_t *s = (const int64_t *)xs.data;
        for (int64_t i = 0; i < cnt; i++) d[i] = s[-i];
    }
}

static inline __attribute__((always_inline)) void copy_list(char *dst, FastList xs, size_t stride) {
    if (stride == 8u) {
        copy_list_8((int64_t *)dst, xs);
        return;
    }
    if (__builtin_expect(xs.span > 0, 1)) {
        int64_t n = xs.span >> 1;
        copy_bytes(dst, xs.data, (size_t)n * stride);
        return;
    }
    while (xs.data && xs.span == 0) {
        copy_bytes(dst, xs.data, stride);
        dst += stride;
        xs = cons_tail(xs, stride);
    }
    int64_t n = xs.span >> 1;
    if (n > 0) {
        copy_bytes(dst, xs.data, (size_t)n * stride);
    } else if (n < 0) {
        int64_t cnt = -n;
        for (int64_t i = 0; i < cnt; i++) {
            copy_bytes(dst, xs.data - (size_t)i * stride, stride);
            dst += stride;
        }
    }
}

/* Full arrays double. A branch, slice or outer-region input detaches its
   live values. The caller writes the new element into the returned slot. */
void *fast_rt_list_grow(FastList *out, const FastList *input, int64_t stride, int64_t hint) {
    FastList xs = *input;
    int64_t n = list_count(xs, (size_t)stride);
    if (n > INT64_MAX / 2) fast_rt_panic("region capacity exceeded");
    int64_t cap = n ? n * 2 : (hint > 0 ? hint : 1);
    char *data = list_storage(cap, (size_t)stride);
    copy_list(data, xs, (size_t)stride);
    ((ListArray *)data - 1)->used = n + 1;
    *out = (FastList){data, 2 * (n + 1) + 1};
    return data + (size_t)n * stride;
}

void fast_rt_list_reverse(FastList *out, const FastList *input, int64_t stride) {
    FastList xs = *input;
    if (!xs.data) {
        *out = xs;
        return;
    }
    int64_t n = xs.span >> 1;
    if (!n) {
        if (__builtin_expect(stride == 8, 1)) {
            n = list_count(xs, 8u);
            int64_t *d = (int64_t *)list_storage(n, 8u);
            copy_list_8(d, xs);
            ((ListArray *)d - 1)->used = n;
            *out = (FastList){(char *)(d + n - 1), -2 * n};
            return;
        }
        n = list_count(xs, (size_t)stride);
        char *data = list_storage(n, (size_t)stride);
        copy_list(data, xs, (size_t)stride);
        ((ListArray *)data - 1)->used = n;
        xs.data = data;
    }
    char *last = n > 0 ? xs.data + (size_t)(n - 1) * stride
                       : xs.data - (size_t)(-n - 1) * stride;
    *out = (FastList){last, -2 * n};
}

static __attribute__((noinline, cold))
void fast_rt_list_append_slow(FastList *out, FastList a, FastList b, int64_t stride) {
    int64_t na = list_count(a, (size_t)stride);
    int64_t nb = list_count(b, (size_t)stride);
    if (na > INT64_MAX / 2 - nb) fast_rt_panic("region capacity exceeded");
    int64_t tot = na + nb;
    if (a.span & 1) {
        ListArray *hdr = (ListArray *)a.data - 1;
        if (hdr->owner == fast_rt_region_depth && hdr->used == na && nb <= hdr->capacity - na) {
            copy_list(a.data + (size_t)na * (size_t)stride, b, (size_t)stride);
            hdr->used = tot;
            *out = (FastList){a.data, 2 * tot + 1};
            return;
        }
    }
    int64_t cap = ((a.span & 1) && na < INT64_MAX / 4 && tot < na * 2) ? na * 2 : tot;
    char *data = list_storage(cap, (size_t)stride);
    copy_list(data, a, (size_t)stride);
    copy_list(data + (size_t)na * (size_t)stride, b, (size_t)stride);
    ((ListArray *)data - 1)->used = tot;
    *out = (FastList){data, 2 * tot + 1};
}

void fast_rt_list_append(FastList *out, const FastList *a_in, const FastList *b_in, int64_t stride) {
    FastList a = *a_in, b = *b_in;
    if (!a.data) { *out = b; return; }
    if (!b.data) { *out = a; return; }
    if (__builtin_expect(stride != 8, 0)) {
        fast_rt_list_append_slow(out, a, b, stride);
        return;
    }
    int64_t na = list_count(a, 8u);
    int64_t nb = list_count(b, 8u);
    if (__builtin_expect(na > INT64_MAX / 2 - nb, 0)) fast_rt_panic("region capacity exceeded");
    int64_t tot = na + nb;
    if (a.span & 1) {
        ListArray *hdr = (ListArray *)a.data - 1;
        if (hdr->owner == fast_rt_region_depth && hdr->used == na && nb <= hdr->capacity - na) {
            copy_list_8((int64_t *)a.data + na, b);
            hdr->used = tot;
            *out = (FastList){a.data, 2 * tot + 1};
            return;
        }
    }
    int64_t cap = ((a.span & 1) && na < INT64_MAX / 4 && tot < na * 2) ? na * 2 : tot;
    int64_t *d = (int64_t *)list_storage(cap, 8u);
    copy_list_8(d, a);
    copy_list_8(d + na, b);
    ((ListArray *)d - 1)->used = tot;
    *out = (FastList){(char *)d, 2 * tot + 1};
}

static __attribute__((noinline, cold))
void fast_rt_list_concat_n_slow(FastList *out, const FastList *parts, int64_t k, int64_t stride) {
    int64_t tot = 0;
    for (int64_t i = 0; i < k; i++) {
        if (!parts[i].data) continue;
        int64_t ni = list_count(parts[i], (size_t)stride);
        if (ni > INT64_MAX / 2 - tot) fast_rt_panic("region capacity exceeded");
        tot += ni;
    }
    if (tot == 0) { *out = (FastList){0, 0}; return; }
    char *data = list_storage(tot, (size_t)stride);
    char *cur = data;
    for (int64_t i = 0; i < k; i++) {
        if (!parts[i].data) continue;
        int64_t ni = list_count(parts[i], (size_t)stride);
        copy_list(cur, parts[i], (size_t)stride);
        cur += (size_t)ni * (size_t)stride;
    }
    ((ListArray *)data - 1)->used = tot;
    *out = (FastList){data, 2 * tot + 1};
}

void fast_rt_list_concat_n(FastList *out, const FastList *parts, int64_t k, int64_t stride) {
    if (__builtin_expect(stride != 8, 0)) {
        fast_rt_list_concat_n_slow(out, parts, k, stride);
        return;
    }
    int64_t tot = 0;
    for (int64_t i = 0; i < k; i++) {
        if (!parts[i].data) continue;
        int64_t ni = list_count(parts[i], 8u);
        if (__builtin_expect(ni > INT64_MAX / 2 - tot, 0)) fast_rt_panic("region capacity exceeded");
        tot += ni;
    }
    if (tot == 0) { *out = (FastList){0, 0}; return; }
    int64_t *d = (int64_t *)list_storage(tot, 8u);
    int64_t *cur = d;
    for (int64_t i = 0; i < k; i++) {
        if (!parts[i].data) continue;
        int64_t ni = list_count(parts[i], 8u);
        copy_list_8(cur, parts[i]);
        cur += ni;
    }
    ((ListArray *)d - 1)->used = tot;
    *out = (FastList){(char *)d, 2 * tot + 1};
}

void fast_rt_list_concat(FastList *out, const FastList *xss_in, int64_t stride) {
    FastList xss = *xss_in;
    if (!xss.data) {
        *out = (FastList){0, 0};
        return;
    }
    int64_t tot = 0;
    FastList it = xss;
    while (it.data && it.span == 0) {
        FastList sub = *(const FastList *)it.data;
        if (sub.data) {
            int64_t ni = list_count(sub, (size_t)stride);
            if (ni > INT64_MAX / 2 - tot) fast_rt_panic("region capacity exceeded");
            tot += ni;
        }
        it = cons_tail(it, sizeof(FastList));
    }
    int64_t n = it.span >> 1;
    if (n > 0) {
        const FastList *arr = (const FastList *)it.data;
        for (int64_t i = 0; i < n; i++) {
            if (!arr[i].data) continue;
            int64_t ni = list_count(arr[i], (size_t)stride);
            if (ni > INT64_MAX / 2 - tot) fast_rt_panic("region capacity exceeded");
            tot += ni;
        }
    } else if (n < 0) {
        const FastList *arr = (const FastList *)it.data;
        int64_t cnt = -n;
        for (int64_t i = 0; i < cnt; i++) {
            FastList sub = arr[-i];
            if (!sub.data) continue;
            int64_t ni = list_count(sub, (size_t)stride);
            if (ni > INT64_MAX / 2 - tot) fast_rt_panic("region capacity exceeded");
            tot += ni;
        }
    }
    if (tot == 0) {
        *out = (FastList){0, 0};
        return;
    }
    char *data = list_storage(tot, (size_t)stride);
    char *cur = data;
    it = xss;
    while (it.data && it.span == 0) {
        FastList sub = *(const FastList *)it.data;
        if (sub.data) {
            int64_t ni = list_count(sub, (size_t)stride);
            copy_list(cur, sub, (size_t)stride);
            cur += (size_t)ni * (size_t)stride;
        }
        it = cons_tail(it, sizeof(FastList));
    }
    n = it.span >> 1;
    if (n > 0) {
        const FastList *arr = (const FastList *)it.data;
        for (int64_t i = 0; i < n; i++) {
            if (!arr[i].data) continue;
            int64_t ni = list_count(arr[i], (size_t)stride);
            copy_list(cur, arr[i], (size_t)stride);
            cur += (size_t)ni * (size_t)stride;
        }
    } else if (n < 0) {
        const FastList *arr = (const FastList *)it.data;
        int64_t cnt = -n;
        for (int64_t i = 0; i < cnt; i++) {
            FastList sub = arr[-i];
            if (!sub.data) continue;
            int64_t ni = list_count(sub, (size_t)stride);
            copy_list(cur, sub, (size_t)stride);
            cur += (size_t)ni * (size_t)stride;
        }
    }
    ((ListArray *)data - 1)->used = tot;
    *out = (FastList){data, 2 * tot + 1};
}

void fast_rt_list_alloc(FastList *out, int64_t n, int64_t stride) {
    if (n <= 0) {
        *out = (FastList){0, 0};
        return;
    }
    char *data = list_storage(n, (size_t)stride);
    ((ListArray *)data - 1)->used = n;
    *out = (FastList){data, 2 * n + 1};
}

static inline int64_t utf8_decode_step(const unsigned char *p, int64_t len, int64_t *idx) {
    int64_t i = *idx;
    unsigned char b0 = p[i];
    if (b0 < 0x80u) { *idx = i + 1; return (int64_t)b0; }
    if ((b0 & 0xE0u) == 0xC0u && i + 1 < len && (p[i + 1] & 0xC0u) == 0x80u) {
        int64_t cp = ((int64_t)(b0 & 0x1Fu) << 6) | (int64_t)(p[i + 1] & 0x3Fu);
        if (cp >= 0x80) { *idx = i + 2; return cp; }
    } else if ((b0 & 0xF0u) == 0xE0u && i + 2 < len &&
               (p[i + 1] & 0xC0u) == 0x80u && (p[i + 2] & 0xC0u) == 0x80u) {
        int64_t cp = ((int64_t)(b0 & 0x0Fu) << 12) | ((int64_t)(p[i + 1] & 0x3Fu) << 6) |
                     (int64_t)(p[i + 2] & 0x3Fu);
        if (cp >= 0x800) { *idx = i + 3; return cp; }
    } else if ((b0 & 0xF8u) == 0xF0u && i + 3 < len &&
               (p[i + 1] & 0xC0u) == 0x80u && (p[i + 2] & 0xC0u) == 0x80u &&
               (p[i + 3] & 0xC0u) == 0x80u) {
        int64_t cp = ((int64_t)(b0 & 0x07u) << 18) | ((int64_t)(p[i + 1] & 0x3Fu) << 12) |
                     ((int64_t)(p[i + 2] & 0x3Fu) << 6) | (int64_t)(p[i + 3] & 0x3Fu);
        if (cp >= 0x10000 && cp <= 0x10FFFF) { *idx = i + 4; return cp; }
    }
    *idx = i + 1;
    return (int64_t)b0;
}

static inline int64_t utf8_char_len(int64_t c) {
    uint64_t u = (uint64_t)c;
    if (u < 0x80u) return 1;
    if (u < 0x800u) return 2;
    if (u < 0x10000u) return 3;
    if (u <= 0x10FFFFu) return 4;
    return 3;
}

static inline int64_t utf8_encode_cp(char *dst, int64_t c) {
    uint64_t u = (uint64_t)c;
    if (__builtin_expect(u < 0x80u, 1)) {
        dst[0] = (char)u;
        return 1;
    }
    if (u < 0x800u) {
        dst[0] = (char)(0xC0u | (u >> 6));
        dst[1] = (char)(0x80u | (u & 0x3Fu));
        return 2;
    }
    if (u < 0x10000u) {
        dst[0] = (char)(0xE0u | (u >> 12));
        dst[1] = (char)(0x80u | ((u >> 6) & 0x3Fu));
        dst[2] = (char)(0x80u | (u & 0x3Fu));
        return 3;
    }
    if (u <= 0x10FFFFu) {
        dst[0] = (char)(0xF0u | (u >> 18));
        dst[1] = (char)(0x80u | ((u >> 12) & 0x3Fu));
        dst[2] = (char)(0x80u | ((u >> 6) & 0x3Fu));
        dst[3] = (char)(0x80u | (u & 0x3Fu));
        return 4;
    }
    dst[0] = (char)0xEF; dst[1] = (char)0xBF; dst[2] = (char)0xBD;
    return 3;
}

#if defined(__clang__)
/* Four equal-width code points. A failed lane leaves all input unconsumed
   for the existing permissive scalar decoder, including isolated surrogates.
   The caller guarantees that a full unaligned 16-byte load is accessible. */
typedef unsigned char AsciiBytes __attribute__((vector_size(8), aligned(1), may_alias));
typedef int64_t AsciiChars __attribute__((vector_size(64), aligned(8), may_alias));
typedef unsigned char UtfBytes __attribute__((vector_size(16), aligned(1), may_alias));
typedef uint32_t UtfLanes __attribute__((vector_size(16)));
typedef int64_t UtfChars __attribute__((vector_size(32), aligned(8), may_alias));

static inline int utf8_four(int64_t *dst, const unsigned char *p) {
    unsigned lead = p[0];
    UtfLanes cp;
    if (lead >= 0xc2 && lead < 0xe0 && (p[2] & 0xe0) == 0xc0) {
        UtfBytes bytes = *(const UtfBytes *)p;
        UtfLanes a = __builtin_convertvector(__builtin_shufflevector(bytes, bytes, 0,2,4,6), UtfLanes);
        UtfLanes b = __builtin_convertvector(__builtin_shufflevector(bytes, bytes, 1,3,5,7), UtfLanes);
        if (!__builtin_reduce_and(((a & 224) == 192) & (a >= 194) & ((b & 192) == 128))) return 0;
        cp = ((a & 31) << 6) | (b & 63);
    } else if (lead >= 0xe0 && lead < 0xf0 && (p[3] & 0xf0) == 0xe0) {
        UtfBytes bytes = *(const UtfBytes *)p;
        UtfLanes a = __builtin_convertvector(__builtin_shufflevector(bytes, bytes, 0,3,6,9), UtfLanes);
        UtfLanes b = __builtin_convertvector(__builtin_shufflevector(bytes, bytes, 1,4,7,10), UtfLanes);
        UtfLanes c = __builtin_convertvector(__builtin_shufflevector(bytes, bytes, 2,5,8,11), UtfLanes);
        cp = ((a & 15) << 12) | ((b & 63) << 6) | (c & 63);
        if (!__builtin_reduce_and(((a & 240) == 224) & ((b & 192) == 128) &
                                  ((c & 192) == 128) & (cp >= 2048))) return 0;
    } else if (lead >= 0xf0 && lead <= 0xf4 && (p[4] & 0xf8) == 0xf0) {
        UtfBytes bytes = *(const UtfBytes *)p;
        UtfLanes a = __builtin_convertvector(__builtin_shufflevector(bytes, bytes, 0,4,8,12), UtfLanes);
        UtfLanes b = __builtin_convertvector(__builtin_shufflevector(bytes, bytes, 1,5,9,13), UtfLanes);
        UtfLanes c = __builtin_convertvector(__builtin_shufflevector(bytes, bytes, 2,6,10,14), UtfLanes);
        UtfLanes d = __builtin_convertvector(__builtin_shufflevector(bytes, bytes, 3,7,11,15), UtfLanes);
        cp = ((a & 7) << 18) | ((b & 63) << 12) | ((c & 63) << 6) | (d & 63);
        if (!__builtin_reduce_and(((a & 248) == 240) & ((b & 192) == 128) &
                                  ((c & 192) == 128) & ((d & 192) == 128) &
                                  (cp >= 65536) & (cp <= 0x10ffff))) return 0;
    } else {
        return 0;
    }
    *(UtfChars *)dst = __builtin_convertvector(cp, UtfChars);
    return lead < 0xe0 ? 8 : (lead < 0xf0 ? 12 : 16);
}
#endif

#if defined(__clang__) && defined(__x86_64__) && !defined(FASTHS_SIMD_SCALAR)
#define FASTHS_AVX2 1
#include <cpuid.h>
#ifdef _WIN32
/* Workers can probe concurrently. Read the immutable UTF-16 startup
   environment without using the shared conversion buffer in lookup_env. */
static int serial_option(const char *key, const char *value) {
    for (size_t i=0; win_env && win_env[i]; ++i) {
        const wchar_t *s=win_env[i];
        size_t k=0;
        while (key[k]) {
            unsigned c=s[k];
            if (c>='a' && c<='z') c-='a'-'A';
            if (c!=(unsigned)key[k]) break;
            ++k;
        }
        if (key[k] || s[k]!='=') continue;
        s+=k+1;
        while (*value && *s==*value) { ++s; ++value; }
        return !*value && !*s;
    }
    return 0;
}

static int serial_disabled(void) {
    return serial_option("FASTHS_HW","off") || serial_option("FASTHS_HW","false") ||
           serial_option("FASTHS_HW","0") || serial_option("FASTHS_SIMD","baseline");
}
#else
static const char *lookup_env(const char *, int64_t);

static int serial_option(const char *value, const char *expected) {
    if (!value) return 0;
    while (*expected && *value == *expected) { value++; expected++; }
    return !*expected && !*value;
}

static int serial_disabled(void) {
    const char *hw = lookup_env("FASTHS_HW", 9);
    return serial_option(hw, "off") || serial_option(hw, "false") || serial_option(hw, "0") ||
           serial_option(lookup_env("FASTHS_SIMD", 11), "baseline");
}
#endif

/* Shared by packed loops, matrices and media. XGETBV is legal only with
   OSXSAVE. AVX2 needs OS state for both XMM and YMM, FMA a separate bit. */
static int simd_features(void) {
    static atomic_int cached;
    int have = atomic_load_explicit(&cached, memory_order_relaxed);
    if (have) return have;
    unsigned a, b, c, d;
    have = 1;
    if (!serial_disabled() && __get_cpuid_max(0, 0) >= 7) {
        __cpuid_count(1, 0, a,b,c,d);
        int fma = !!(c & bit_FMA);
        if ((c & bit_OSXSAVE) && (c & bit_AVX)) {
            __asm__ volatile("xgetbv" : "=a"(a), "=d"(d) : "c"(0));
            if ((a & 6) == 6) {
                __cpuid_count(7, 0, a,b,c,d);
                if (b & bit_AVX2) have = 2 + fma;
            }
        }
    }
    atomic_store_explicit(&cached, have, memory_order_relaxed);
    return have;
}

__attribute__((target("avx2"),noinline))
static int64_t reduce_int_avx2(const int64_t *data, int64_t span, int64_t op) {
    return reduce_int(data, span, op);
}

__attribute__((target("avx2"),noinline))
static int64_t utf8_ascii_avx2(int64_t *dst, const unsigned char *p, int64_t len) {
    typedef char Bytes32 __attribute__((vector_size(32), aligned(1), may_alias));
    int64_t i = 0;
    /* A 24-byte list header frequently misaligns all wide stores. */
    while (i < len && ((uintptr_t)(dst + i) & 31)) {
        if (p[i] & 128) return i;
        dst[i] = p[i];
        i++;
    }
    for (; len - i >= 32; i += 32) {
        if (__builtin_ia32_pmovmskb256(*(const Bytes32 *)(p + i))) break;
        for (int j = 0; j < 32; j += 8) {
            *(AsciiChars *)(dst + i + j) = __builtin_convertvector(*(const AsciiBytes *)(p + i + j), AsciiChars);
        }
    }
    return i;
}
#endif

/* Reserve half the L1 ways for the other plane and the surrounding
 * working set. A line-aligned stride reaches sets/gcd(stride,sets)
 * sets. The caller clips the hint and the final strip independently. */
static int64_t strip_rows(uint64_t stride, unsigned line, unsigned sets, unsigned ways) {
    if (line < 16 || line > 256 || (line & (line - 1)) ||
        !sets || sets > 1024 || (sets & (sets - 1)) || !ways || ways > 64) {
        line = 64; sets = 64; ways = 8;
    }
    if (stride % (line / 8)) return 32;
    unsigned step = (unsigned)(stride / (line / 8)) & (sets - 1);
    unsigned common = step ? (step & (0u - step)) : sets;
    unsigned rows = (ways > 1 ? ways / 2 : 1) * (sets / common);
    return rows < 32 ? rows : 32;
}

static unsigned zip_geometry(void) {
    unsigned line = 64, sets = 64, ways = 8;
#ifdef FASTHS_AVX2
    static atomic_uint geometry;
    unsigned packed = atomic_load_explicit(&geometry, memory_order_relaxed);
    if (!packed) {
        if (simd_features() >= 2) {
            unsigned max = __get_cpuid_max(0x80000000u, 0);
            unsigned leaf = max >= 0x8000001du ? 0x8000001du : 4u;
            for (unsigned i = 0; i < 8; i++) {
                unsigned a, b, c, d;
                __cpuid_count(leaf, i, a, b, c, d);
                if (!(a & 31)) break;
                if ((a & 31) != 1 || ((a >> 5) & 7) != 1) continue;
                if ((b & 4095) < 256 && c < 1024 && (b >> 22) < 64) {
                    line = (b & 4095) + 1;
                    sets = c + 1;
                    ways = (b >> 22) + 1;
                }
                break;
            }
        }
        packed = (ways << 20) | (sets << 9) | line;
        atomic_store_explicit(&geometry, packed, memory_order_relaxed);
    }
    line = packed & 511; sets = (packed >> 9) & 2047; ways = packed >> 20;
#endif
    return (ways << 20) | (sets << 9) | line;
}

int64_t fast_rt_block_rows(int64_t stride) {
    unsigned g = zip_geometry();
    return strip_rows((uint64_t)stride, g & 511, (g >> 9) & 2047, g >> 20);
}

/* Score one contiguous four-lane group against the scalar work it
 * replaces. Count split cache lines over one full alignment cycle.
 * This hint is never an alignment precondition for the vector loads. */
static int zip_profitable(uint64_t count, int op, uintptr_t a, uintptr_t b, uintptr_t c, unsigned line) {
    if (line < 32 || line > 256 || (line & (line-1))) line = 64;
    unsigned splits = !!(a & 31) + !!(c & 31) + (op && (b & 31));
    unsigned saving = op == 6 ? 2 : (op ? 4 : 3);
    unsigned cycle = line / 32;
    uint64_t groups = count / 4;
    return groups >= 2 && groups * saving >= 8 + splits * ((groups+cycle-1)/cycle);
}

/* Operate on unsigned lanes, so each result wraps exactly like MIR.
 * Loads for both operands precede the store even on identical views.
 * Keep the operation switch outside the loop. */
#define ZIP_CASE(code, expr) case code: \
    for (int64_t i = 0; i < count; i++) z[i] = (expr); \
    break
#define ZIP_OPS() do { \
    switch (op) { \
        ZIP_CASE(0, x[i]); \
        ZIP_CASE(1, x[i] + y[i]); \
        ZIP_CASE(2, x[i] - y[i]); \
        ZIP_CASE(3, x[i] ^ y[i]); \
        ZIP_CASE(4, x[i] & y[i]); \
        ZIP_CASE(5, x[i] | y[i]); \
        ZIP_CASE(6, x[i] * y[i]); \
    } \
} while (0)

#ifdef FASTHS_AVX2
__attribute__((target("avx2"),noinline))
static void zip_int_avx2(const uint64_t *a, const uint64_t *b, uint64_t *out, int64_t count, int64_t op) {
    typedef uint64_t Lanes __attribute__((vector_size(32), aligned(1), may_alias));
    const Lanes *x = (const Lanes *)a, *y = (const Lanes *)b;
    Lanes *z = (Lanes *)out;
    ZIP_OPS();
}
#endif

static int zip_compatible(const void *source, const void *target, uint64_t bytes) {
    uintptr_t a = (uintptr_t)source, b = (uintptr_t)target;
    return a == b || (a < b ? b - a : a - b) >= bytes;
}

/* Failure must be side effect free: the caller retries the complete
 * scalar loop, including its exact first failing bounds check. */
int64_t fast_rt_try_zip_int(const uint64_t *a, int64_t an, const uint64_t *b, int64_t bn,
                            uint64_t *out, int64_t n, int64_t lo, int64_t hi,
                            int64_t offset, int64_t op) {
    if (lo < 0 || hi <= lo || offset < 0 || op < 0 || op > 6 ||
        hi > an || hi > bn || hi > n || offset > an - hi || offset > bn - hi || offset > n - hi ||
        an > INT64_MAX/8 || bn > INT64_MAX/8 || n > INT64_MAX/8) return 0;
    int64_t first = offset + lo, count = hi - lo;
    const uint64_t *x = a + first, *y = b + first;
    uint64_t *z = out + first;
    uint64_t bytes = (uint64_t)count * 8;
    if (!zip_compatible(x, z, bytes) || !zip_compatible(y, z, bytes)) return 0;
#ifdef FASTHS_AVX2
    if (count >= 8 && simd_features() >= 2 &&
        zip_profitable(count, op, (uintptr_t)x, (uintptr_t)y, (uintptr_t)z, zip_geometry() & 511)) {
        zip_int_avx2(x, y, z, count / 4, op);
        int64_t done = count & ~INT64_C(3);
        x += done; y += done; z += done; count -= done;
    }
#endif
    ZIP_OPS();
    return 1;
}
#undef ZIP_OPS
#undef ZIP_CASE

/* Endpoints suffice even for negative strides. Bound both factors
 * before multiplying so no signed intermediate can overflow. */
struct zip_range {
    uintptr_t first, low, high;
    int64_t start, stride;
};

static int zip_range(struct zip_range *r, const uint64_t *data, int64_t n, int64_t lo, int64_t hi,
                     int64_t stride, int64_t off) {
    if (n <= 0 || n > INT64_MAX/8 || stride < INT32_MIN || stride > INT32_MAX ||
        off < -(INT64_MAX/8) || off > INT64_MAX/8) return 0;
    int64_t f = lo*stride+off, l = (hi-1)*stride+off;
    if (f < 0 || f >= n || l < 0 || l >= n) return 0;
    r->start = f < l ? f : l;
    r->stride = stride;
    r->first = (uintptr_t)(data+f);
    r->low = (uintptr_t)(data+r->start);
    r->high = (uintptr_t)(data+(f > l ? f : l));
    return 1;
}

/* Ascending physical addresses are L + step*i and R + pitch*j.
 * Solve step*i == R-L (mod pitch), then clip to the common span.
 * Logical lanes can run in either direction. */
static int zip_separate(const struct zip_range *a, const struct zip_range *z, int64_t count) {
    if (a->first == z->first && a->stride == z->stride) return 1;
    uintptr_t delta = a->low < z->low ? z->low-a->low : a->low-z->low;
    if (delta % 8) return 0;
    if (a->high < z->low || z->high < a->low || count == 1) return 1;
    uint64_t step = a->stride < 0 ? -a->stride : a->stride;
    uint64_t pitch = z->stride < 0 ? -z->stride : z->stride;
    uint64_t diff = delta / 8;
    /* A broadcast aliases every iteration or none. Equal strides at
     * distinct origins can only meet at different logical lanes. */
    if (!step || a->stride == z->stride) return diff % pitch != 0;

    /* x == step*u and y == step*v modulo pitch. Keep coefficients
     * reduced, so even q*v is at most 2^62 for the checked strides. */
    uint64_t x = step, y = pitch, u = 1, v = 0;
    while (y) {
        uint64_t q = x / y, rem = x % y;
        uint64_t next = (u + pitch - (q*v)%pitch) % pitch;
        x = y; y = rem;
        u = v; v = next;
    }
    if (diff % x) return 1;
    uint64_t period = pitch / x;
    uint64_t rhs = (diff / x) % period;
    if (a->low > z->low) rhs = period - rhs;
    uint64_t residue = (u * rhs) % period;
    uint64_t lower = a->low < z->low ? (diff + step-1)/step : 0;
    uintptr_t end = a->high < z->high ? a->high : z->high;
    uint64_t upper = (end - a->low) / 8 / step;
    uint64_t first = lower + (residue + period - lower%period) % period;
    if (first > upper) return 1;
    /* Different affine maps can agree at only one logical lane. */
    if (first + period <= upper) return 0;
    uintptr_t addr = a->low + first*step*8;
    uint64_t lane = a->stride < 0 ? (uint64_t)count-1-first : first;
    uintptr_t dist = addr < z->first ? z->first-addr : addr-z->first;
    return dist / 8 == lane*pitch;
}

#ifdef FASTHS_AVX2
__attribute__((target("avx2"),noinline))
static void zip_reverse_avx2(const uint64_t *src, uint64_t *dst, int64_t count) {
    typedef uint64_t Lanes __attribute__((vector_size(32), aligned(1), may_alias));
    while (count >= 4) {
        count -= 4;
        Lanes v = *(const Lanes *)(src+count);
        *(Lanes *)dst = __builtin_shufflevector(v,v,3,2,1,0);
        dst += 4;
    }
    while (count) *dst++ = src[--count];
}
#endif

int64_t fast_rt_try_affine_int(const uint64_t *a, int64_t an, const uint64_t *b, int64_t bn,
                               uint64_t *out, int64_t n, int64_t lo, int64_t hi,
                               int64_t sx, int64_t ox, int64_t sy, int64_t oy,
                               int64_t sz, int64_t oz, int64_t op) {
    struct zip_range x, y, z;
    if (lo < 0 || hi <= lo || hi > INT32_MAX || !sz || op < 0 || op > 6) return 0;
    int64_t count = hi-lo;
    /* A copy passes the source twice. For opposite unit strides the
     * lower physical endpoint and extent suffice for disjoint spans. */
    if (op == 0 && a == b && an == bn && sx == sy && ox == oy &&
        ((sx == -1 && sz == 1) || (sx == 1 && sz == -1))) {
        if (an < count || n < count || an > INT64_MAX/8 || n > INT64_MAX/8 ||
            ox < -(INT64_MAX/8) || ox > INT64_MAX/8 || oz < -(INT64_MAX/8) || oz > INT64_MAX/8) return 0;
        int64_t l = sx < 0 ? ox-(hi-1) : ox+lo;
        int64_t r = sz < 0 ? oz-(hi-1) : oz+lo;
        if (l < 0 || r < 0 || l > an-count || r > n-count) return 0;
        const uint64_t *src = a+l;
        uint64_t *dst = out+r;
        uintptr_t p = (uintptr_t)src, q = (uintptr_t)dst;
        if ((p < q ? q-p : p-q) >= (uint64_t)count*8) {
#ifdef FASTHS_AVX2
            if (count >= 8 && simd_features() >= 2 &&
                zip_profitable(count, 0, (uintptr_t)(src+count), 0, q, zip_geometry() & 511)) {
                zip_reverse_avx2(src,dst,count);
                return 1;
            }
#endif
            while (count) *dst++ = src[--count];
            return 1;
        }
    }
    if (!zip_range(&x,a,an,lo,hi,sx,ox) || !zip_range(&y,b,bn,lo,hi,sy,oy) ||
        !zip_range(&z,out,n,lo,hi,sz,oz) ||
        !zip_separate(&x,&z,hi-lo) || !zip_separate(&y,&z,hi-lo)) return 0;
    if (sx == sz && sy == sz && (sz == 1 || sz == -1)) {
        return fast_rt_try_zip_int(a+x.start,count,b+y.start,count,out+z.start,count,0,count,0,op);
    }
    for (int64_t i = lo; i < hi; ++i) {
        uint64_t u = a[sx*i+ox], v = b[sy*i+oy];
        switch (op) {
            case 1: u += v; break;
            case 2: u -= v; break;
            case 3: u ^= v; break;
            case 4: u &= v; break;
            case 5: u |= v; break;
            case 6: u *= v; break;
        }
        out[sz*i+oz] = u;
    }
    return 1;
}

int64_t fast_rt_reduce_int(const int64_t *data, int64_t span, int64_t op) {
    if (!span) return op == 5 ? -1 : 0;
    if (span < 0) {
        data += span + 1;
        span = -span;
    }
#ifdef FASTHS_AVX2
    if (span >= 128 && simd_features() >= 2) return reduce_int_avx2(data, span, op);
#endif
    return reduce_int(data, span, op);
}

static inline int64_t utf8_ascii_prefix(int64_t *dst, const unsigned char *p, int64_t len) {
    int64_t i = 0;
    while (len - i >= 8) {
        if (((const FastU64U *)(p + i))->v & UINT64_C(0x8080808080808080)) break;
        for (int j = 0; j < 8; j++) dst[i + j] = p[i + j];
        i += 8;
    }
    return i;
}

void fast_rt_str_to_chars(FastList *out, const char *p, int64_t len) {
    if (len <= 0) {
        *out = (FastList){0, 0};
        return;
    }
    char *data = list_storage(len, 8u);
    int64_t *dst = (int64_t *)data;
    const unsigned char *up = (const unsigned char *)p;
    int64_t cnt = 0;
    int64_t i = 0;
#ifdef FASTHS_AVX2
    /* The 8x expansion fits a 32 KiB working set up to 4096 bytes.
       Use the ordinary loop for longer streaming writes. */
    if (len >= 128 && len <= 4096 && up[0] < 128 && simd_features() >= 2) {
        i = utf8_ascii_avx2(dst, up, len);
        cnt = i;
    }
#endif
    while (len - i >= 8) {
        if (up[i] < 0x80u) {
            int64_t ascii = utf8_ascii_prefix(dst + cnt, up + i, len - i);
            if (ascii) {
                i += ascii;
                cnt += ascii;
            } else {
                dst[cnt++] = up[i++];
            }
        } else {
#if defined(__clang__)
            if (len - i >= 16) {
                int consumed = utf8_four(dst + cnt, up + i);
                if (consumed) {
                    cnt += 4;
                    i += consumed;
                    continue;
                }
            }
#endif
            dst[cnt++] = utf8_decode_step(up, len, &i);
        }
    }
    while (i < len) {
        unsigned char b = up[i];
        if (__builtin_expect(b < 0x80u, 1)) {
            dst[cnt++] = (int64_t)b;
            i++;
        } else {
            dst[cnt++] = utf8_decode_step(up, len, &i);
        }
    }
    ((ListArray *)data - 1)->used = cnt;
    *out = (FastList){data, 2 * cnt + 1};
}

void fast_rt_str_from_chars(FastStr *out, const FastList *input) {
    FastList xs = *input;
    if (!xs.data) {
        out->ptr = "";
        out->len = 0;
        return;
    }
    int64_t bytes = 0;
    int non_ascii = 0;
    FastList cur = xs;
    while (cur.data && cur.span == 0) {
        int64_t cp = *(const int64_t *)cur.data;
        if (__builtin_expect((uint64_t)cp >= 0x80u, 0)) { non_ascii = 1; bytes += utf8_char_len(cp); }
        else bytes++;
        cur = cons_tail(cur, 8u);
    }
    int64_t k = cur.span / 2;
    if (k > 0) {
        const int64_t *src = (const int64_t *)cur.data;
        for (int64_t i = 0; i < k; i++) {
            int64_t cp = src[i];
            if (__builtin_expect((uint64_t)cp >= 0x80u, 0)) { non_ascii = 1; bytes += utf8_char_len(cp); }
            else bytes++;
        }
    } else if (k < 0) {
        const int64_t *src = (const int64_t *)cur.data;
        int64_t cnt = -k;
        for (int64_t i = 0; i < cnt; i++) {
            int64_t cp = src[-i];
            if (__builtin_expect((uint64_t)cp >= 0x80u, 0)) { non_ascii = 1; bytes += utf8_char_len(cp); }
            else bytes++;
        }
    }
    char *buf = (char *)fast_alloc_inline(bytes);
    int64_t idx = 0;
    if (__builtin_expect(!non_ascii, 1)) {
        while (xs.data && xs.span == 0) {
            buf[idx++] = (char)(*(const int64_t *)xs.data);
            xs = cons_tail(xs, 8u);
        }
        if (k > 0) {
            const int64_t *src = (const int64_t *)xs.data;
            for (int64_t i = 0; i < k; i++) buf[idx + i] = (char)src[i];
        } else if (k < 0) {
            const int64_t *src = (const int64_t *)xs.data;
            int64_t cnt = -k;
            for (int64_t i = 0; i < cnt; i++) buf[idx + i] = (char)src[-i];
        }
    } else {
        while (xs.data && xs.span == 0) {
            idx += utf8_encode_cp(buf + idx, *(const int64_t *)xs.data);
            xs = cons_tail(xs, 8u);
        }
        if (k > 0) {
            const int64_t *src = (const int64_t *)xs.data;
            for (int64_t i = 0; i < k; i++) idx += utf8_encode_cp(buf + idx, src[i]);
        } else if (k < 0) {
            const int64_t *src = (const int64_t *)xs.data;
            int64_t cnt = -k;
            for (int64_t i = 0; i < cnt; i++) idx += utf8_encode_cp(buf + idx, src[-i]);
        }
    }
    out->ptr = buf;
    out->len = bytes;
}
