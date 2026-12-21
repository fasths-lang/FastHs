/* Standalone kernel and differential oracle. The runtime never links libc
   conversion functions. Input contains only short, valid decimal tokens
   unless mode 'invalid' is selected. */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

extern int64_t fast_rt_decimal_bits(int64_t, const char *, int64_t);
extern int64_t fast_rt_read_int(void);

static uint64_t clock_ns(void) {
    struct timespec t;
    timespec_get(&t, TIME_UTC);
    return (uint64_t)t.tv_sec * 1000000000 + t.tv_nsec;
}

int fast_main(int32_t argc, char **argv) {
    if (argc < 3) return 1;
    int n = atoi(argv[2]);
    uint64_t hash = 0;
    uint64_t start = clock_ns();
    if (argv[1][0] == 'i') {
        for (int i = 0; i < n; ++i)
            hash = hash * 33 + (uint64_t)fast_rt_read_int();
    } else {
        char line[4096];
        for (int i = 0; i < n; ++i) {
            if (!fgets(line, sizeof line, stdin)) return 2;
            size_t len = strcspn(line, "\n");
            line[len] = 0;
            int64_t a = fast_rt_decimal_bits(32, line, len);
            int64_t b = fast_rt_decimal_bits(64, line, len);
            if (argv[1][0] == 'v') {
                union { float f; uint32_t raw; } x = { .f = strtof(line, NULL) };
                union { double f; uint64_t raw; } y = { .f = strtod(line, NULL) };
                if ((uint32_t)a != x.raw || (uint64_t)b != y.raw) {
                    fprintf(stderr, "mismatch %d %s %x/%x %llx/%llx\n", i, line, (unsigned)a, x.raw,
                            (unsigned long long)b, (unsigned long long)y.raw);
                    return 3;
                }
            }
            if (argv[1][0] == 'e' && (a != -1 || b != -1)) return 4;
            hash = (hash * 33 + (uint64_t)a) * 33 + (uint64_t)b;
        }
    }
    printf("%llu %llu\n", (unsigned long long)hash, (unsigned long long)(clock_ns()-start));
    return 0;
}
