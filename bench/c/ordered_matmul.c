/* Linux microbenchmark for the ordinary ordered matrix fallback. Build
   with the runtime flags in docs/NUMERICS.md. Exclude allocation,
   packing and CPU dispatch from both timers. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#define FAST_POOL_SIZE (32ULL<<20)
#define FASTHS_SIMD_SCALAR
#define FASTHS_SHA2_SCALAR
#define main runtime_main
#include "../../rt/fastrt.c"
#undef main

/* Same views and rounding as the original row-column-dot loop. */
static void dots(char *c, const char *a, const char *b,
                 int64_t first, int64_t m, int64_t k, int64_t n) {
#pragma clang fp contract(off)
    for (int64_t i = first; i < m; ++i) {
        for (int64_t j = 0; j < n; ++j) {
            double s = 0;
            for (int64_t t = 0; t < k; ++t)
                s += mat_read(a, i*k+t) * mat_read(b, t*n+j);
            mat_write(c, i*n+j, s);
        }
    }
}

static int64_t clock_ns(void) {
    struct timespec t;
    if (clock_gettime(CLOCK_MONOTONIC, &t)) abort();
    return t.tv_sec*1000000000LL + t.tv_nsec;
}

static int compare_ns(const void *a, const void *b) {
    int64_t x = *(const int64_t *)a, y = *(const int64_t *)b;
    return (x > y) - (x < y);
}

static void measure(int m, int k, int n) {
    enum { trials = 11 };
    int64_t samples[2][trials];
    size_t bytes = m*n*sizeof(double);
    char *a = malloc(m*k*sizeof(double)), *b = malloc(k*n*sizeof(double));
    char *c = malloc(bytes), *ref = malloc(bytes);
    if (!a || !b || !c || !ref) abort();
    for (int i = 0; i < m*k; ++i) mat_write(a, i, (i%31-15)/13.0);
    for (int j = 0; j < k*n; ++j) mat_write(b, j, (j%29-14)/17.0);
    dots(ref, a, b, 0, m, k, n);
    int reps = 1 + 3000000/(m*k*n);
    for (int t = 0; t <= trials; ++t) {
        for (int step = 0; step < 2; ++step) {
            int tiled = (step+t)%2;
            memset(c, 0xff, bytes);
            int64_t start = clock_ns();
            for (int z = 0; z < reps; ++z) {
                if (tiled) mat_ordered_rows(c, a, b, 0, m, k, n);
#ifdef FASTHS_COMPARE_FIXED8
                /* The previous dispatch used scalar dots below eight columns. */
                else if (n >= 8) mat_ordered8(c, a, b, 0, m, k, n);
#endif
                else dots(c, a, b, 0, m, k, n);
                __asm__ volatile("":::"memory");
            }
            int64_t elapsed = clock_ns() - start;
            if (memcmp(c, ref, bytes)) {
                fprintf(stderr, "different results at m=%d k=%d n=%d tiled=%d\n", m, k, n, tiled);
                exit(1);
            }
            if (t) samples[tiled][t-1] = elapsed;
        }
    }
    for (int i = 0; i < 2; ++i)
        qsort(samples[i], trials, sizeof(int64_t), compare_ns);
    double before = (double)samples[0][trials/2]/reps;
    double after = (double)samples[1][trials/2]/reps;
    printf("%4d %4d %4d %12.1f %12.1f %7.3fx\n", m, k, n, before, after, before/after);
    free(a);
    free(b);
    free(c);
    free(ref);
}

int main(void) {
#ifdef FASTHS_COMPARE_FIXED8
    puts("   m    k    n    fixed8_ns     tiles_ns  speedup");
#else
    puts("   m    k    n      dots_ns     tiles_ns  speedup");
#endif
    measure(2, 4, 4);
    measure(1, 4, 8);
    measure(4, 65, 12);
    measure(3, 7, 15);
    measure(3, 65, 17);
    measure(3, 63, 24);
    measure(64, 65, 35);
    measure(15, 127, 39);
    measure(32, 257, 128);
    measure(127, 512, 255);
    measure(128, 513, 512);
    return 0;
}
