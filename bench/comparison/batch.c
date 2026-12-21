/* Hand-reduced control. Each input depends on the previous output. */
#include <inttypes.h>
#include <stdio.h>

static uint64_t term(uint64_t n) {
    uint64_t a = 0, b = 1;
#ifdef SKIP_LEADING
    const int top = n ? 63 - __builtin_clzll(n) : -1;
#else
    const int top = 19;
#endif
    for (int i = top; i >= 0; --i) {
        const uint64_t even = a * (2 * b - a);
        const uint64_t odd = a * a + b * b;
        if ((n >> i) & 1) {
            a = odd;
            b = even + odd;
        } else {
            a = even;
            b = odd;
        }
    }
    return a;
}

static uint64_t weighted(uint64_t n) {
    const uint64_t groups = n / 7;
    uint64_t sum = 91 * groups + 147 * groups * (groups - 1) / 2;
    for (uint64_t i = 7 * groups + 1; i <= n; ++i)
        sum += (i % 7) * i;
    return sum;
}

static uint64_t filtered(uint64_t n) {
    const uint64_t k = (n + 3) / 4;
    return 8 * k + 12 * k * (k - 1);
}

int main(void) {
    uint64_t count, state;
    if (scanf("%" SCNu64 " %" SCNu64, &count, &state) != 2) return 2;
    for (uint64_t j = 0; j < count; ++j) {
        uint64_t n = state & 1048575;
        state = 33 * state + term(n) + weighted(n) + filtered(n);
    }
    printf("%" PRId64 "\n", (int64_t)state);
    return 0;
}
