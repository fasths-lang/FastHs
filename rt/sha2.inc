/* FIPS 180-4 SHA-224/256. One partial block per call, no input-sized
   temporaries. The returned digest is the sole region allocation. */
static const uint32_t sha2_k[64] = {
    0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
    0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
    0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
    0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
    0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
    0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
    0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
    0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2,
};
static const uint32_t sha2_iv256[8] = {
    0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19
};
static const uint32_t sha2_iv224[8] = {
    0xc1059ed8, 0x367cd507, 0x3070dd17, 0xf70e5939, 0xffc00b31, 0x68581511, 0x64f98fa7, 0xbefa4fa4
};

static inline uint32_t sha2_ror(uint32_t x, unsigned n) {
    return (x >> n) | (x << (32u - n));
}

static void sha2_scalar(uint32_t *s, const unsigned char *p) {
    uint32_t w[64];
    for (int i = 0; i < 16; ++i, p += 4)
        w[i] = (uint32_t)p[0] << 24 | (uint32_t)p[1] << 16 | (uint32_t)p[2] << 8 | p[3];
    for (int i = 16; i < 64; ++i) {
        uint32_t x = w[i-15], y = w[i-2];
        uint32_t small0 = sha2_ror(x, 7) ^ sha2_ror(x, 18) ^ (x >> 3);
        uint32_t small1 = sha2_ror(y, 17) ^ sha2_ror(y, 19) ^ (y >> 10);
        w[i] = small1 + w[i-7] + small0 + w[i-16];
    }
    uint32_t a = s[0], b = s[1], c = s[2], d = s[3];
    uint32_t e = s[4], f = s[5], g = s[6], h = s[7];
    for (int i = 0; i < 64; ++i) {
        uint32_t big0 = sha2_ror(a, 2) ^ sha2_ror(a, 13) ^ sha2_ror(a, 22);
        uint32_t big1 = sha2_ror(e, 6) ^ sha2_ror(e, 11) ^ sha2_ror(e, 25);
        uint32_t t1 = h + big1 + (g ^ (e & (f ^ g))) + sha2_k[i] + w[i];
        uint32_t t2 = big0 + ((a & b) | ((a ^ b) & c));
        h = g; g = f; f = e; e = d + t1;
        d = c; c = b; b = a; a = t1 + t2;
    }
    s[0] += a; s[1] += b; s[2] += c; s[3] += d;
    s[4] += e; s[5] += f; s[6] += g; s[7] += h;
}

#if defined(__clang__) && defined(__x86_64__) && !defined(_WIN32) && !defined(FASTHS_SHA2_SCALAR)
#define FASTHS_SHA2_BLOCK sha2_x86
#include <cpuid.h>
#include <immintrin.h>

static int sha2_accelerated(void) {
    static _Atomic int cached;
    int flag = atomic_load_explicit(&cached, memory_order_relaxed);
    if (!flag) {
        unsigned a, b, c, d;
        flag = __get_cpuid(1, &a, &b, &c, &d) && (c & bit_SSSE3) && (c & bit_SSE4_1)
            && __get_cpuid_count(7, 0, &a, &b, &c, &d) && (b & bit_SHA) ? 1 : -1;
        atomic_store_explicit(&cached, flag, memory_order_relaxed);
    }
    return flag > 0;
}

__attribute__((target("sha,ssse3,sse4.1")))
static void sha2_x86(uint32_t *s, const unsigned char *p) {
    const __m128i swap = _mm_setr_epi8(3,2,1,0,7,6,5,4,11,10,9,8,15,14,13,12);
    /* SHA256RNDS2 alternates the ABEF and CDGH halves, most significant lane first. */
    __m128i t = _mm_shuffle_epi32(_mm_loadu_si128((const __m128i *)s), 0xb1);
    __m128i r = _mm_shuffle_epi32(_mm_loadu_si128((const __m128i *)(s+4)), 0x1b);
    __m128i abef = _mm_alignr_epi8(t, r, 8), cdgh = _mm_blend_epi16(r, t, 0xf0);
    __m128i first = abef, second = cdgh, w[4];
#pragma clang loop unroll(full)
    for (int group = 0; group < 16; ++group) {
        int i = group & 3;
        if (group < 4) {
            w[i] = _mm_shuffle_epi8(_mm_loadu_si128((const __m128i *)(p + 16*i)), swap);
        } else {
            __m128i prev = w[(i+3)&3];
            __m128i x = _mm_sha256msg1_epu32(w[i], w[(i+1)&3]);
            x = _mm_add_epi32(x, _mm_alignr_epi8(prev, w[(i+2)&3], 4));
            w[i] = _mm_sha256msg2_epu32(x, prev);
        }
        __m128i m = _mm_add_epi32(w[i], _mm_loadu_si128((const __m128i *)(sha2_k + 4*group)));
        cdgh = _mm_sha256rnds2_epu32(cdgh, abef, m);
        abef = _mm_sha256rnds2_epu32(abef, cdgh, _mm_shuffle_epi32(m, 0x0e));
    }
    t = _mm_shuffle_epi32(_mm_add_epi32(abef, first), 0x1b);
    r = _mm_shuffle_epi32(_mm_add_epi32(cdgh, second), 0xb1);
    _mm_storeu_si128((__m128i *)s, _mm_blend_epi16(t, r, 0xf0));
    _mm_storeu_si128((__m128i *)(s+4), _mm_alignr_epi8(r, t, 8));
}
#elif defined(__clang__) && defined(__AARCH64EL__) && !defined(FASTHS_SHA2_SCALAR) && \
      (defined(__linux__) || (defined(__APPLE__) && defined(__ARM_FEATURE_SHA2)))
#define FASTHS_SHA2_BLOCK sha2_arm
#include <arm_neon.h>
#ifdef __linux__
#include <sys/auxv.h>
#include <asm/hwcap.h>
#endif

static int sha2_accelerated(void) {
#ifdef __linux__
    static _Atomic int cached;
    int flag = atomic_load_explicit(&cached, memory_order_relaxed);
    if (!flag) {
        flag = (getauxval(AT_HWCAP) & HWCAP_SHA2) ? 1 : -1;
        atomic_store_explicit(&cached, flag, memory_order_relaxed);
    }
    return flag > 0;
#else
    return 1; /* Apple target explicitly guarantees SHA2. */
#endif
}

/* Keep the extension local to the compression function. Unaligned input
   and streaming padding are handled exactly as for the generic backend. */
__attribute__((target("sha2")))
static void sha2_arm(uint32_t *s, const unsigned char *p) {
    uint32x4_t a = vld1q_u32(s), b = vld1q_u32(s + 4);
    uint32x4_t first = a, second = b, w[4];
#pragma clang loop unroll(full)
    for (int group = 0; group < 16; ++group) {
        int i = group & 3;
        if (group < 4) {
            w[i] = vreinterpretq_u32_u8(vrev32q_u8(vld1q_u8(p + 16*i)));
        } else {
            uint32x4_t t = vsha256su0q_u32(w[i], w[(i+1)&3]);
            w[i] = vsha256su1q_u32(t, w[(i+2)&3], w[(i+3)&3]);
        }
        uint32x4_t m = vaddq_u32(w[i], vld1q_u32(sha2_k + 4*group));
        uint32x4_t prev = a;
        a = vsha256hq_u32(a, b, m);
        b = vsha256h2q_u32(b, prev, m);
    }
    vst1q_u32(s, vaddq_u32(a, first));
    vst1q_u32(s + 4, vaddq_u32(b, second));
}
#endif

typedef struct {
    uint32_t state[8];
    uint64_t total;
    unsigned char tail[64];
    void (*block)(uint32_t *, const unsigned char *);
} Sha2;

static void sha2_init(Sha2 *ctx, int64_t mode) {
    if (mode != 224 && mode != 256) fast_rt_panic("invalid SHA-2 variant");
    const uint32_t *iv = mode == 256 ? sha2_iv256 : sha2_iv224;
    for (int i = 0; i < 8; ++i) ctx->state[i] = iv[i];
    ctx->total = 0;
    ctx->block = sha2_scalar;
#ifdef FASTHS_SHA2_BLOCK
    if (sha2_accelerated()) ctx->block = FASTHS_SHA2_BLOCK;
#endif
}

static void sha2_update(Sha2 *ctx, const char *data, int64_t len) {
    if (!len) return;
    if (len < 0 || (uint64_t)len > UINT64_MAX / 8 - ctx->total)
        fast_rt_panic("invalid SHA-2 length");
    size_t n = (size_t)len, used = ctx->total & 63;
    ctx->total += n;
    if (used) {
        size_t take = n < 64 - used ? n : 64 - used;
        copy_bytes((char *)ctx->tail + used, data, take);
        if (used + take < 64) return;
        ctx->block(ctx->state, ctx->tail);
        data += take;
        n -= take;
    }
    while (n >= 64) {
        ctx->block(ctx->state, (const unsigned char *)data);
        n -= 64;
        data += 64;
    }
    if (n) copy_bytes((char *)ctx->tail, data, n);
}

static void sha2_finish(Sha2 *ctx, FastStr *out, int64_t mode) {
    size_t used = ctx->total & 63;
    ctx->tail[used++] = 0x80;
    if (used > 56) {
        while (used < 64) ctx->tail[used++] = 0;
        ctx->block(ctx->state, ctx->tail);
        used = 0;
    }
    while (used < 56) ctx->tail[used++] = 0;
    for (int i = 0; i < 8; ++i)
        ctx->tail[63-i] = (unsigned char)((ctx->total * 8) >> (8*i));
    ctx->block(ctx->state, ctx->tail);
    unsigned char *dst = fast_alloc_inline(mode / 8);
    for (int i = 0; i < mode / 8; ++i)
        dst[i] = (unsigned char)(ctx->state[i / 4] >> (24 - 8*(i % 4)));
    out->ptr = (const char *)dst;
    out->len = mode / 8;
}

void fast_rt_sha2_str(FastStr *out, int64_t mode, const char *data, int64_t len) {
    Sha2 ctx;
    sha2_init(&ctx, mode);
    sha2_update(&ctx, data, len);
    sha2_finish(&ctx, out, mode);
}

/* A list can have a linked prefix and a packed suffix in either direction.
   Strip the packed ownership bit and avoid advancing past the final element. */
static const char *sha2_next(FastList *xs, size_t stride) {
    const char *head = xs->data;
    if (!xs->span) {
        *xs = cons_tail(*xs, stride);
    } else {
        int64_t n = xs->span >> 1;
        if (n == 1 || n == -1) xs->data = NULL;
        else if (n > 0) { xs->data += stride; xs->span -= 2; }
        else { xs->data -= stride; xs->span += 2; }
    }
    return head;
}

void fast_rt_sha2_chunks(FastStr *out, int64_t mode, char *data, int64_t span) {
    Sha2 ctx;
    sha2_init(&ctx, mode);
    FastList xs = {data, span};
    while (xs.data) {
        const FastStr *chunk = (const FastStr *)sha2_next(&xs, sizeof(FastStr));
        sha2_update(&ctx, chunk->ptr, chunk->len);
    }
    sha2_finish(&ctx, out, mode);
}

void fast_rt_sha2_bytes(FastStr *out, int64_t mode, char *data, int64_t span) {
    Sha2 ctx;
    sha2_init(&ctx, mode);
    FastList xs = {data, span};
    while (xs.data) {
        if (ctx.total == UINT64_MAX / 8) fast_rt_panic("invalid SHA-2 length");
        /* Word8 uses an Int slot, including in packed FastHs lists. */
        ctx.tail[ctx.total++ & 63] = (unsigned char)*(const int64_t *)sha2_next(&xs, 8);
        if (!(ctx.total & 63)) ctx.block(ctx.state, ctx.tail);
    }
    sha2_finish(&ctx, out, mode);
}
