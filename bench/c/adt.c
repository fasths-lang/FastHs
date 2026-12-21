#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>

typedef struct {
    int64_t x;
    int64_t k;
} Step;

static int is_done(Step st) {
    return st.x <= 1;
}

static Step collatz_step(Step st) {
    if (st.x % 2 == 0) {
        Step r = { st.x / 2, st.k + 1 };
        return r;
    } else {
        Step r = { 3 * st.x + 1, st.k + 1 };
        return r;
    }
}

static int64_t collatz_len(int64_t n) {
    Step st = { n, 0 };
    while (!is_done(st)) {
        st = collatz_step(st);
    }
    return st.k;
}

int main(void) {
    int64_t m = 0;
    if (scanf("%" SCNd64, &m) != 1) return 1;
    int64_t best = 0;
    for (int64_t n = m; n > 0; n--) {
        int64_t c = collatz_len(n);
        if (c > best) best = c;
    }
    printf("%" PRId64 "\n", best);
    return 0;
}
