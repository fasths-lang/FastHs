/* Synthetic stream of increments, decrements, absolute snapshots and resets.
   C computes an independent unsigned rolling checksum and bounded counter.
   Link a separately compiled FastHs object, without LTO. */
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#include <time.h>
#define main unused_runtime_main
#include "fastrt.c"
#undef main

extern int64_t qa_step(int64_t, int64_t);
extern int64_t qa_update(int64_t, int64_t, int64_t);

static uint64_t now(void) {
    struct timespec ts;
    if (clock_gettime(CLOCK_MONOTONIC, &ts)) _Exit(2);
    return (uint64_t)ts.tv_sec * 1000000000 + ts.tv_nsec;
}

enum { BINS = 16384 };
static uint64_t times[BINS], samples, worst;
static uint64_t quantile(unsigned permille) {
    uint64_t need = (samples * permille + 999) / 1000, seen = 0;
    for (int i = 0; i < BINS; i++) {
        seen += times[i];
        if (seen >= need) return (uint64_t)i;
    }
    _Exit(2);
}

int main(int argc, char **argv) {
    if (argc != 4) return 2;
    uint64_t minimum = strtoull(argv[1], NULL, 10), seconds = strtoull(argv[2], NULL, 10);
    uint64_t random = strtoull(argv[3], NULL, 10), count = 0, kinds[4] = {0};
    uint64_t state = 0, digest = 0, expected = 0, reference = 0;
    fast_rt_init(argc, argv);
    uint64_t start = now(), last = start, t = 0;
    do {
        /* Check the clock once per batch. Never extrapolate completed work. */
        uint64_t n = count < minimum && minimum - count < 65536 ? minimum - count : 65536;
        for (uint64_t i = 0; i < n; i++) {
            random ^= random << 13;
            random ^= random >> 7;
            random ^= random << 17;
            unsigned op = random & 255;
            unsigned kind = op < 127 ? 0 : op < 254 ? 1 : op == 254 ? 2 : 3;
            uint64_t amount = (random >> 8) & 65535;
            kinds[kind]++;
            if (kind == 0) expected += amount;
            if (kind == 1) expected = expected < amount ? 0 : expected - amount;
            if (kind == 2) expected = amount;
            if (kind == 3) expected = 0;
            if (expected > 1000000) expected = 1000000;
            reference = (reference << 5) + reference + expected;
            if ((count & 1023) == 0) t = now();
            state = (uint64_t)qa_update((int64_t)state, kind, (int64_t)amount);
            digest = (uint64_t)qa_step((int64_t)digest, (int64_t)state);
            if ((count & 1023) == 0) {
                uint64_t ns = now() - t;
                if (ns > worst) worst = ns;
                times[ns < BINS ? ns : BINS - 1]++;
                samples++;
            }
            if (state != expected || digest != reference) {
                fprintf(stderr, "stream mismatch at event %" PRIu64 "\n", count);
                return 1;
            }
            count++;
        }
        uint64_t current = now();
        if (current - last >= UINT64_C(60000000000)) {
            fprintf(stderr, "heartbeat events=%" PRIu64 " elapsed_ns=%" PRIu64 "\n", count, current - start);
            last = current;
        }
    } while (count < minimum || now() - start < seconds * UINT64_C(1000000000));

    uint64_t elapsed = now() - start;
    printf("{\"events\":%" PRIu64 ",\"elapsed_ns\":%" PRIu64 ",\"checksum\":\"%016" PRIx64 "\","
           "\"kinds\":[%" PRIu64 ",%" PRIu64 ",%" PRIu64 ",%" PRIu64 "],"
           "\"samples\":%" PRIu64 ",\"p50_ns\":%" PRIu64 ",\"p99_ns\":%" PRIu64 ","
           "\"p999_ns\":%" PRIu64 ",\"max_ns\":%" PRIu64 ",\"overflow_bin\":%" PRIu64,
           count, elapsed, digest, kinds[0], kinds[1], kinds[2], kinds[3],
           samples, quantile(500), quantile(990), quantile(999), worst, times[BINS-1]);
#ifdef FAST_RT_TRACK
    printf(",\"allocations\":%" PRId64 ",\"region_peak_bytes\":%" PRId64 ",\"region_depth\":%" PRId64,
           stats.allocations, stats.peak, fast_rt_region_depth);
#endif
    puts("}");
    return 0;
}
