/* Clang on Win64 uses compiler-rt's i128 division ABI. The MSVC CRT
   does not provide it. Use the same unsigned bit representation for all
   four helpers. The LLVM guards run before these calls, including for
   signed minimum divided by -1. Keep this translation unit freestanding. */
typedef unsigned __int128 FastU128;

#if defined(__x86_64__) && (defined(__clang__) || defined(__GNUC__))
/* DIV returns both results. Callers prove d != 0 and x >> 64 < d,
   so the quotient fits. Writing x / d in 128-bit C here would call
   __udivti3 again. */
static inline __attribute__((always_inline))
unsigned long long wide_div64(FastU128 x, unsigned long long d, unsigned long long *rem) {
    unsigned long long lo = (unsigned long long)x, hi = (unsigned long long)(x >> 64);
    __asm__("divq %2" : "+a"(lo), "+d"(hi) : "r"(d) : "cc");
    *rem = hi;
    return lo;
}
#else
static unsigned wide_leading_zeros(FastU128 x) {
    unsigned long long hi = (unsigned long long)(x >> 64);
    return hi ? __builtin_clzll(hi) : 64u + __builtin_clzll((unsigned long long)x);
}
#endif

static FastU128 wide_divrem(FastU128 x, FastU128 d, FastU128 *rem) {
    if (!d) __builtin_trap();
    if (x < d) {
        *rem = x;
        return 0;
    }
    if (!(x >> 64)) {
        unsigned long long a = (unsigned long long)x, b = (unsigned long long)d;
        *rem = a % b;
        return a / b;
    }
    if ((x >> 1) < d) {
        *rem = x - d;
        return 1;
    }
#if defined(__x86_64__) && (defined(__clang__) || defined(__GNUC__))
    unsigned long long high = (unsigned long long)(x >> 64);
    unsigned long long divisor = (unsigned long long)d, r;
    if (!(d >> 64)) {
        /* Divide the high limb first only when DIV would overflow. */
        FastU128 q = 0;
        if (high >= divisor) {
            q = (FastU128)(high / divisor) << 64;
            x = ((FastU128)(high % divisor) << 64) | (unsigned long long)x;
        }
        q |= wide_div64(x, divisor, &r);
        *rem = r;
        return q;
    }

    /* Let m = 2^k and a = floor(d/m)*m. Dropping k low bits gives
       2^63 <= a/m < 2^64 and (x/m) < 2^127, so DIV cannot overflow.
       0 <= x/a - x/d = x*(d-a)/(a*d) < 4*(m-1)/m^2 <= 1.
       Thus floor(x/a) is exact or one too large. Subtract one first
       to make the product fit, then correct the remainder once. */
    unsigned k = 64u - __builtin_clzll((unsigned long long)(d >> 64));
    FastU128 q = wide_div64(x >> k, (unsigned long long)(d >> k), &r) - 1;
    FastU128 left = x - q * d;
    FastU128 adjust = left >= d;
    *rem = left - (d & (0 - adjust));
    return q + adjust;
#else
    /* x >= d > 0, so both counts are defined and the shift fits. */
    unsigned shift = wide_leading_zeros(d) - wide_leading_zeros(x);
    d <<= shift;
    FastU128 q = 0;
    for (;;) {
        FastU128 bit = x >= d;
        q = (q << 1) | bit;
        x -= d & (0 - bit);
        if (!shift) break;
        --shift;
        d >>= 1;
    }
    *rem = x;
    return q;
#endif
}

FastU128 __udivti3(FastU128 x, FastU128 d) {
    FastU128 rem;
    return wide_divrem(x, d, &rem);
}

FastU128 __umodti3(FastU128 x, FastU128 d) {
    FastU128 rem;
    wide_divrem(x, d, &rem);
    return rem;
}

static FastU128 wide_magnitude(FastU128 x) {
    return x >> 127 ? 0 - x : x;
}

FastU128 __divti3(FastU128 x, FastU128 d) {
    FastU128 q = __udivti3(wide_magnitude(x), wide_magnitude(d));
    return (x ^ d) >> 127 ? 0 - q : q;
}

FastU128 __modti3(FastU128 x, FastU128 d) {
    FastU128 rem = __umodti3(wide_magnitude(x), wide_magnitude(d));
    return x >> 127 ? 0 - rem : rem;
}
