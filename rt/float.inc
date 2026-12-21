/* Decimal <-> IEEE binary32/binary64, using fixed-size stack storage.
   A binary64 rounding midpoint has at most 769 significant decimal digits
   ((2^54-1) * 5^1075). One sticky bit covers arbitrarily long input tails. */
#define FP_DIGITS 800
#define FP_BASE 1000000000u

typedef struct {
    unsigned char digits[FP_DIGITS];
    int used, exponent, sticky; /* exponent is the place of the first digit */
} FPDecimal;

typedef struct {
    int fraction_bits, bias;
    uint64_t infinity;
} FPFormat;

static const FPFormat binary32 = {23, 127, UINT64_C(0x7f800000)};
static const FPFormat binary64 = {52, 1023, UINT64_C(0x7ff0000000000000)};

static void fp_digit(FPDecimal *d, int digit) {
    if (d->used < FP_DIGITS) d->digits[d->used++] = (unsigned char)digit;
    else if (digit) d->sticky = 1;
}

static int fp_compare(const FPDecimal *a, const FPDecimal *b) {
    if (!a->used || !b->used) return (a->used != 0) - (b->used != 0);
    if (a->exponent != b->exponent) return a->exponent < b->exponent ? -1 : 1;
    int n = a->used > b->used ? a->used : b->used;
    for (int i = 0; i < n; i++) {
        int av = i < a->used ? a->digits[i] : 0;
        int bv = i < b->used ? b->digits[i] : 0;
        if (av != bv) return av < bv ? -1 : 1;
    }
    return a->sticky - b->sticky;
}

/* Expand m * 2^e exactly. For negative e use m * 5^(-e) * 10^e. */
static void fp_exact(FPDecimal *d, uint64_t m, int e) {
    uint32_t limbs[(FP_DIGITS + 8) / 9];
    int count = 0;
    d->used = d->sticky = d->exponent = 0;
    if (!m) return;
    while (m) {
        limbs[count++] = (uint32_t)(m % FP_BASE);
        m /= FP_BASE;
    }
    int remaining = e < 0 ? -e : e;
    while (remaining) {
        int step = e < 0 ? 12 : 29;
        if (step > remaining) step = remaining;
        uint32_t factor = 1;
        if (e >= 0) factor <<= step;
        else for (int i = 0; i < step; i++) factor *= 5;
        uint64_t carry = 0;
        for (int i = 0; i < count; i++) {
            uint64_t v = (uint64_t)limbs[i] * factor + carry;
            limbs[i] = (uint32_t)(v % FP_BASE);
            carry = v / FP_BASE;
        }
        if (carry) limbs[count++] = (uint32_t)carry;
        remaining -= step;
    }
    for (int i = count - 1; i >= 0; i--) {
        uint32_t v = limbs[i];
        for (uint32_t place = FP_BASE / 10; place; place /= 10) {
            int digit = (int)(v / place);
            if (digit || d->used) fp_digit(d, digit);
            v %= place;
        }
    }
    d->exponent = d->used - 1 + (e < 0 ? e : 0);
}

/* The successor of m * 2^e is (m+1) * 2^e, also at binade boundaries. */
static void fp_boundary(FPDecimal *d, const FPFormat *f, uint64_t bits, int midpoint) {
    uint64_t hidden = UINT64_C(1) << f->fraction_bits;
    int exponent = (int)(bits >> f->fraction_bits);
    uint64_t m = (bits & (hidden - 1)) + (exponent ? hidden : 0);
    int e = (exponent ? exponent : 1) - f->bias - f->fraction_bits;
    if (midpoint) { m = 2 * m + 1; e--; }
    fp_exact(d, m, e);
}

/* Round an exact positive ratio with numerator and denominator <= 10^18.
   These ratios are normal in both formats. Normalize into [1,2) and
   consume the remaining fraction in chunks that fit in a uint64_t.
   No dependency on the host FP rounding mode or intermediate precision. */
static uint64_t fp_ratio(uint64_t a, uint64_t b, const FPFormat *f) {
    int exponent = __builtin_clzll(b) - __builtin_clzll(a);
    if (exponent >= 0) b <<= exponent;
    else a <<= -exponent;
    if (a < b) { a <<= 1; exponent--; }
    uint64_t r = a - b;
    uint64_t frac = 0;
    int chunk = __builtin_clzll(b);
    int left = f->fraction_bits;
    while (r && left) {
        int width = left < chunk ? left : chunk;
        r <<= width;
        frac = (frac << width) | (r / b);
        r %= b;
        left -= width;
    }
    frac <<= left;
    uint64_t bits = ((uint64_t)(exponent + f->bias) << f->fraction_bits) | frac;
    return bits + (r > b-r || (r == b-r && (bits & 1)));
}

static uint64_t fp_round(const FPDecimal *d, const FPFormat *f) {
    if (!d->used || d->exponent < -324) return 0;
    if (d->exponent > 308) return f->infinity;
    if (d->used <= 18 && d->exponent < 18) {
        int shift = d->exponent + 1 - d->used;
        if (shift >= -18) {
            uint64_t a = 0, b = 1;
            for (int i = 0; i < d->used; ++i) a = 10*a + d->digits[i];
            for (int i = 0; i < shift; ++i) a *= 10;
            for (int i = 0; i > shift; --i) b *= 10;
            return fp_ratio(a, b, f);
        }
    }
    uint64_t lo = 0, hi = f->infinity;
    FPDecimal candidate;
    while (hi - lo > 1) {
        uint64_t mid = lo + (hi - lo) / 2;
        fp_boundary(&candidate, f, mid, 0);
        int cmp = fp_compare(d, &candidate);
        if (cmp == 0) return mid;
        if (cmp > 0) lo = mid;
        else hi = mid;
    }
    fp_boundary(&candidate, f, lo, 1);
    int cmp = fp_compare(d, &candidate);
    return cmp > 0 || (cmp == 0 && (lo & 1)) ? hi : lo;
}

typedef struct {
    const char *text;
    int64_t len, pos;
    int from_stdin;
} FPSource;

static int fp_next(FPSource *s) {
    if (s->from_stdin) return next_char();
    return s->pos < s->len ? (unsigned char)s->text[s->pos++] : -1;
}

static int fp_end(FPSource *s, int c) {
    return c < 0 || (s->from_stdin && is_space_ch(c));
}

#if defined(__SIZEOF_INT128__)
/* Entry q is floor(10^(16*q) / 2^scale), normalized to 128 bits.
   The integer inequalities for every entry are checked by verify_runtime.py.
   Splitting at multiples of 16 keeps both this table and the exact
   decimal significand (at most 19 + 15 digits) small. */
typedef struct { uint64_t hi, lo; int scale; } FPScale;
static const FPScale fp_scales[] = {
    {UINT64_C(0xcd42a11346f34f7d), UINT64_C(0x0092757bf2623727), -1297}, /* 1e-352 */
    {UINT64_C(0xe3e27a444d8d98b7), UINT64_C(0xfd1b1b2308169b25), -1244}, /* 1e-336 */
    {UINT64_C(0xfd00b897478238d0), UINT64_C(0x8920b098955522b4), -1191}, /* 1e-320 */
    {UINT64_C(0x8c71dcd9ba0b4925), UINT64_C(0x9ff0c08b7f1d0b14), -1137}, /* 1e-304 */
    {UINT64_C(0x9becce62836ac577), UINT64_C(0x4ee367f9430aec32), -1084}, /* 1e-288 */
    {UINT64_C(0xad1c8eab5ee43b66), UINT64_C(0xda3243650005eecf), -1031}, /* 1e-272 */
    {UINT64_C(0xc0314325637a1939), UINT64_C(0xfa911155fefb5308),  -978}, /* 1e-256 */
    {UINT64_C(0xd5605fcdcf32e1d6), UINT64_C(0xfb1e4a9a90880a64),  -925}, /* 1e-240 */
    {UINT64_C(0xece53cec4a314ebd), UINT64_C(0xa4f8bf5635246428),  -872}, /* 1e-224 */
    {UINT64_C(0x8380dea93da4bc60), UINT64_C(0x4247cb9e59f71e6d),  -818}, /* 1e-208 */
    {UINT64_C(0x91ff83775423cc06), UINT64_C(0x7b6306a34627ddcf),  -765}, /* 1e-192 */
    {UINT64_C(0xa21727db38cb002f), UINT64_C(0xb8ada00e5a506a7c),  -712}, /* 1e-176 */
    {UINT64_C(0xb3f4e093db73a093), UINT64_C(0x59ed216765690f56),  -659}, /* 1e-160 */
    {UINT64_C(0xc7caba6e7c5382c8), UINT64_C(0xfe64a52ee96b8fc0),  -606}, /* 1e-144 */
    {UINT64_C(0xddd0467c64bce4a0), UINT64_C(0xac7cb3f6d05ddbde),  -553}, /* 1e-128 */
    {UINT64_C(0xf64335bcf065d37d), UINT64_C(0x4d4617b5ff4a16d5),  -500}, /* 1e-112 */
    {UINT64_C(0x88b402f7fd75539b), UINT64_C(0x11dbcb0218ebb414),  -446}, /* 1e-96 */
    {UINT64_C(0x97c560ba6b0919a5), UINT64_C(0xdccd879fc967d41a),  -393}, /* 1e-80 */
    {UINT64_C(0xa87fea27a539e9a5), UINT64_C(0x3f2398d747b36224),  -340}, /* 1e-64 */
    {UINT64_C(0xbb127c53b17ec159), UINT64_C(0x5560c018580d5d52),  -287}, /* 1e-48 */
    {UINT64_C(0xcfb11ead453994ba), UINT64_C(0x67de18eda5814af2),  -234}, /* 1e-32 */
    {UINT64_C(0xe69594bec44de15b), UINT64_C(0x4c2ebe687989a9b3),  -181}, /* 1e-16 */
    {UINT64_C(0x8000000000000000), UINT64_C(0x0000000000000000),  -127}, /* 1e0 */
    {UINT64_C(0x8e1bc9bf04000000), UINT64_C(0x0000000000000000),   -74}, /* 1e16 */
    {UINT64_C(0x9dc5ada82b70b59d), UINT64_C(0xf020000000000000),   -21}, /* 1e32 */
    {UINT64_C(0xaf298d050e4395d6), UINT64_C(0x9670b12b7f410000),    32}, /* 1e48 */
    {UINT64_C(0xc2781f49ffcfa6d5), UINT64_C(0x3cbf6b71c76b25fb),    85}, /* 1e64 */
    {UINT64_C(0xd7e77a8f87daf7fb), UINT64_C(0xdc33745ec97be906),   138}, /* 1e80 */
    {UINT64_C(0xefb3ab16c59b14a2), UINT64_C(0xc5cfe94ef3ea101e),   191}, /* 1e96 */
    {UINT64_C(0x850fadc09923329e), UINT64_C(0x03e2cf6bc604ddb0),   245}, /* 1e112 */
    {UINT64_C(0x93ba47c980e98cdf), UINT64_C(0xc66f336c36b10137),   298}, /* 1e128 */
    {UINT64_C(0xa402b9c5a8d3a6e7), UINT64_C(0x5f16206c9c6209a6),   351}, /* 1e144 */
    {UINT64_C(0xb616a12b7fe617aa), UINT64_C(0x577b986b314d6009),   404}, /* 1e160 */
    {UINT64_C(0xca28a291859bbf93), UINT64_C(0x7d7b8f7503cfdcfe),   457}, /* 1e176 */
    {UINT64_C(0xe070f78d3927556a), UINT64_C(0x85bbe253f47b1417),   510}, /* 1e192 */
    {UINT64_C(0xf92e0c3537826145), UINT64_C(0xa7709a56ccdf8a82),   563}, /* 1e208 */
    {UINT64_C(0x8a5296ffe33cc92f), UINT64_C(0x82bd6b70d99aaa6f),   617}, /* 1e224 */
    {UINT64_C(0x9991a6f3d6bf1765), UINT64_C(0xacca6da1e0a8ef29),   670}, /* 1e240 */
    {UINT64_C(0xaa7eebfb9df9de8d), UINT64_C(0xddbb901b98feeab7),   723}, /* 1e256 */
    {UINT64_C(0xbd49d14aa79dbc82), UINT64_C(0x4b2d8644d8a74e18),   776}, /* 1e272 */
    {UINT64_C(0xd226fc195c6a2f8c), UINT64_C(0x73832eec6fff3111),   829}, /* 1e288 */
    {UINT64_C(0xe950df20247c83fd), UINT64_C(0x47c6b82ef32a2069),   882}, /* 1e304 */
};

static const uint64_t fp_tens[] = {
    1, 10, 100, 1000, 10000, 100000, 1000000, 10000000,
    100000000, 1000000000, 10000000000, 100000000000,
    1000000000000, 10000000000000, 100000000000000, 1000000000000000
};

static inline __attribute__((always_inline)) int fp_cached(uint64_t m, int power, const FPFormat *f, uint64_t *out) {
    if (!m) { *out = 0; return 1; }
    if (power < -352 || power >= 320) return 0;
    unsigned index = (unsigned)(power + 352);
    const FPScale *s = &fp_scales[index / 16];
    __uint128_t x = (__uint128_t)m * fp_tens[index % 16];
    uint64_t h = (uint64_t)(x >> 64);
    int left = h ? __builtin_clzll(h) : 64 + __builtin_clzll((uint64_t)x);
    x <<= left;
    uint64_t hi = (uint64_t)(x >> 64), lo = (uint64_t)x;

    /* Let C be the exact scaled power and B = 2^64. This is a lower
       bound on x*C/B^2. Two fractional cross terms, the low product
       and the table truncation each contribute strictly less than 1. */
    __uint128_t p = (__uint128_t)hi * s->hi
                  + (((__uint128_t)hi * s->lo) >> 64)
                  + (((__uint128_t)lo * s->hi) >> 64);
    uint64_t top = (uint64_t)(p >> 64);
    int leading = 62 + (int)(top >> 63);
    int exponent = s->scale + 128 - left + 64 + leading + f->bias;
    if (exponent <= 0 || exponent >= 2 * f->bias + 1) return 0;
    int discard = leading - f->fraction_bits;
    uint64_t half = UINT64_C(1) << (discard - 1);
    uint64_t tail = top & (2*half - 1);

    /* Exact product is in [p,p+4). If the interval touches a midpoint
       use the exact decimal path, including for true ties. The hidden
       bit adds one to the biased exponent. Carry into the next binade
       (including infinity) then needs no special case. */
    if ((tail == half && (uint64_t)p == 0) ||
        (tail == half - 1 && (uint64_t)p >= UINT64_MAX - 3)) return 0;
    *out = ((uint64_t)(exponent - 1) << f->fraction_bits)
         + (top >> discard) + (tail >= half);
    return 1;
}

/* Only complete decimal slices are accepted here. Every rejection
   (including excessive precision) resumes the full parser at byte zero. */
static inline __attribute__((always_inline)) int fp_short_slice(const unsigned char *text, int64_t n, const FPFormat *f, uint64_t *out) {
    if (n <= 0 || n > 32) return 0;
    uint64_t sign = 0;
    int i = 0;
    if (*text == '-' || *text == '+') {
        if (*text == '-') sign = UINT64_C(1) << (f == &binary32 ? 31 : 63);
        i++;
    }
    int first = i, fraction = 0;
    uint64_t m = 0;
    while (i < n && (unsigned)(text[i] - '0') < 10)
        m = m * 10 + (text[i++] - '0');
    if (i == first) return 0;
    int digits = i - first;
    if (i < n && text[i] == '.') {
        int start = ++i;
#if defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__
        while (i + 8 <= n) {
            uint64_t w;
            __builtin_memcpy(&w, text + i, 8);
            if (((w + UINT64_C(0x4646464646464646)) |
                 (w - UINT64_C(0x3030303030303030))) & UINT64_C(0x8080808080808080)) break;
            w -= UINT64_C(0x3030303030303030);
            w = (10*w + (w >> 8)) & UINT64_C(0x00ff00ff00ff00ff);
            w = (100*w + (w >> 16)) & UINT64_C(0x0000ffff0000ffff);
            m = m * UINT64_C(100000000) + (w & 0xffff) * 10000 + (w >> 32);
            i += 8;
        }
#endif
        while (i < n && (unsigned)(text[i] - '0') < 10)
            m = m * 10 + (text[i++] - '0');
        fraction = i - start;
        if (!fraction) return 0;
    }
    /* All accepted mantissas fit in uint64_t. Wrapped accumulators
       from longer decimal sequences are discarded unconditionally. */
    if (digits + fraction > 19) return 0;
    int power = 0;
    if (i < n && (text[i] == 'e' || text[i] == 'E')) {
        i++;
        int neg = i < n && text[i] == '-';
        if (neg || (i < n && text[i] == '+')) i++;
        if (i == n || n - i > 3) return 0;
        while (i < n && (unsigned)(text[i] - '0') < 10)
            power = power * 10 + (text[i++] - '0');
        if (neg) power = -power;
    }
    uint64_t bits;
    if (i != n || !fp_cached(m, power - fraction, f, &bits)) return 0;
    *out = sign | bits;
    return 1;
}
#endif

static int fp_parse(FPSource *s, const FPFormat *f, uint64_t *bits) {
#if defined(__SIZEOF_INT128__)
    if (!s->from_stdin && fp_short_slice((const unsigned char *)s->text, s->len, f, bits)) return 1;
#endif
    FPDecimal d;
    d.used = d.sticky = 0;
    int c = fp_next(s);
    if (s->from_stdin) while (is_space_ch(c)) c = fp_next(s);
    uint64_t sign = 0;
    if (c == '+' || c == '-') {
        if (c == '-') sign = f == &binary32 ? UINT64_C(1) << 31 : UINT64_C(1) << 63;
        c = fp_next(s);
    }
    if (c == 'I' || c == 'N') {
        int nan = c == 'N';
        const char *word = nan ? "NaN" : "Infinity";
        while (*word && c == *word) { word++; c = fp_next(s); }
        if (*word || !fp_end(s, c)) return 0;
        *bits = sign | f->infinity | (nan ? UINT64_C(1) << (f->fraction_bits - 1) : 0);
        return 1;
    }
    if (c < '0' || c > '9') return 0;
    int fractional = 0;
    int64_t place = 0;
    for (;;) {
        int digit = c - '0';
        if (fractional && !d.used) place--;
        if (!fractional && d.used) place++;
        if (d.used || digit) fp_digit(&d, digit);
        c = fp_next(s);
        if (!fractional && c == '.') {
            fractional = 1;
            c = fp_next(s);
            if (c < '0' || c > '9') return 0;
        }
        if (c < '0' || c > '9') break;
    }
    if (c == 'e' || c == 'E') {
        c = fp_next(s);
        int neg = c == '-';
        if (neg || c == '+') c = fp_next(s);
        if (c < '0' || c > '9') return 0;
        int64_t exponent = 0;
        do {
            if (exponent <= (INT64_MAX - 9) / 10) exponent = 10 * exponent + (c - '0');
            else exponent = INT64_MAX;
            c = fp_next(s);
        } while (c >= '0' && c <= '9');
        if (neg) place = place < INT64_MIN + exponent ? INT64_MIN : place - exponent;
        else place = place > INT64_MAX - exponent ? INT64_MAX : place + exponent;
    }
    if (!fp_end(s, c)) return 0;
    d.exponent = place > 1000 ? 1000 : place < -1000 ? -1000 : (int)place;
    *bits = sign | fp_round(&d, f);
    return 1;
}

/* All-ones is a NaN payload that the decimal grammar never produces. */
int64_t fast_rt_decimal_bits(int64_t width, const char *p, int64_t len) {
    FPSource src = {p, len, 0, 0};
    uint64_t bits;
    return fp_parse(&src, width == 32 ? &binary32 : &binary64, &bits) ? (int64_t)bits : -1;
}

/* A decimal rounds back to this float iff it lies between its two
   binary midpoints. Try the nearest decimal at each precision first. */
static void fp_shortest(FPDecimal *out, const FPFormat *f, uint64_t bits) {
    FPDecimal exact, low, high;
    fp_boundary(&exact, f, bits, 0);
    fp_boundary(&low, f, bits - 1, 1);
    fp_boundary(&high, f, bits, 1);
    const int inclusive = !(bits & 1);
    uint64_t prefix = 0;
    for (int n = 1; n <= (f == &binary32 ? 9 : 17); n++) {
        prefix = 10 * prefix + (n <= exact.used ? exact.digits[n - 1] : 0);
        int next = n < exact.used ? exact.digits[n] : 0;
        int round_up = next > 5;
        if (next == 5) {
            int k = n + 1;
            while (k < exact.used && exact.digits[k] == 0) k++;
            round_up = k < exact.used || (prefix & 1);
        }
        for (int attempt = 0; attempt < 2; attempt++) {
            uint64_t v = prefix + (attempt ? !round_up : round_up);
            fp_exact(out, v, 0);
            out->exponent += exact.exponent - n + 1;
            int l = fp_compare(out, &low), h = fp_compare(out, &high);
            if ((l > 0 || (l == 0 && inclusive)) && (h < 0 || (h == 0 && inclusive))) {
                while (out->used > 1 && out->digits[out->used - 1] == 0) out->used--;
                return;
            }
        }
    }
    fast_rt_panic("internal error formatting floating-point number");
}

static size_t fp_format(char *buf, const FPFormat *f, uint64_t bits) {
    uint64_t sign = f == &binary32 ? UINT64_C(1) << 31 : UINT64_C(1) << 63;
    size_t n = 0;
    int neg = (bits & sign) != 0;
    bits &= sign - 1;
    if (neg && bits <= f->infinity) buf[n++] = '-';
    if (bits == 0 || bits >= f->infinity) {
        const char *s = bits == 0 ? "0.0" : bits == f->infinity ? "Infinity" : "NaN";
        while (*s) buf[n++] = *s++;
        return n;
    }
    FPDecimal d;
    fp_shortest(&d, f, bits);
    int scientific = d.exponent < -4 || d.exponent >= 16;
    int point = scientific ? 1 : d.exponent + 1;
    if (point <= 0) buf[n++] = '0';
    for (int i = 0; i < point; i++) buf[n++] = i < d.used ? '0' + d.digits[i] : '0';
    buf[n++] = '.';
    for (int i = point; i < 0; i++) buf[n++] = '0';
    if (point >= d.used) buf[n++] = '0';
    for (int i = point > 0 ? point : 0; i < d.used; i++) buf[n++] = '0' + d.digits[i];
    if (scientific) {
        buf[n++] = 'e';
        n += format_int(d.exponent, buf + n);
    }
    return n;
}

typedef union { float value; uint32_t bits; } Float32;
typedef union { double value; uint64_t bits; } Float64;

static uint64_t fp_require(FPSource src, const FPFormat *f) {
    uint64_t bits;
    if (!fp_parse(&src, f, &bits)) fast_rt_panic("invalid floating-point input");
    return bits;
}

float fast_rt_f32_parse(const char *p, int64_t len) {
    Float32 v = {.bits = (uint32_t)fp_require((FPSource){p, len, 0, 0}, &binary32)};
    return v.value;
}

double fast_rt_f64_parse(const char *p, int64_t len) {
    Float64 v = {.bits = fp_require((FPSource){p, len, 0, 0}, &binary64)};
    return v.value;
}

float fast_rt_f32_read(void) {
    Float32 v = {.bits = (uint32_t)fp_require((FPSource){.from_stdin = 1}, &binary32)};
    return v.value;
}

double fast_rt_f64_read(void) {
    Float64 v = {.bits = fp_require((FPSource){.from_stdin = 1}, &binary64)};
    return v.value;
}

static void fp_print(const FPFormat *f, uint64_t bits) {
    char buf[64];
    size_t n = fp_format(buf, f, bits);
    buf[n++] = '\n';
    fd_write_buf(1, buf, n);
}

void fast_rt_f32_print(float x) { fp_print(&binary32, ((Float32){.value = x}).bits); }
void fast_rt_f64_print(double x) { fp_print(&binary64, ((Float64){.value = x}).bits); }

static void fp_show(FastStr *out, const FPFormat *f, uint64_t bits) {
    char buf[64];
    size_t n = fp_format(buf, f, bits);
    char *p = fast_rt_alloc((int64_t)n);
    copy_bytes(p, buf, n);
    out->ptr = p;
    out->len = (int64_t)n;
}

void fast_rt_f32_show(FastStr *out, float x) { fp_show(out, &binary32, ((Float32){.value = x}).bits); }
void fast_rt_f64_show(FastStr *out, double x) { fp_show(out, &binary64, ((Float64){.value = x}).bits); }

int64_t fast_rt_f64_truncate(double x) {
    if (!(x >= -0x1p63 && x < 0x1p63)) fast_rt_panic("floating-point value out of Int range");
    return (int64_t)x;
}

int64_t fast_rt_f32_truncate(float x) { return fast_rt_f64_truncate(x); }
