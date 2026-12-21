#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
/* Native adversarial checks independent of FastHs code generation.
   Include the scheduler so the wraparound test can seed private cursors. */
#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include "../rt/parallel.c"

_Noreturn void fast_rt_panic(const char *message) {
    fprintf(stderr, "%s\n", message);
    abort();
}

static _Atomic unsigned arrived;
static _Atomic unsigned hits[8192];

static void mark(const void *context, void *output, int64_t lo, int64_t hi) {
    int64_t n = *(const int64_t *)context;
    assert(0 <= lo && lo < hi && hi <= n);
    for (int64_t i = lo; i < hi; ++i) {
        assert(atomic_fetch_add(&hits[i], 1) == 0);
        ((int64_t *)output)[i] = n - i;
    }
}

/* Serial emulation, dropped participants or duplicate initial chunks
   cannot satisfy this barrier. The runner imposes a deadlock timeout. */
static void rendezvous(const void *context, void *output, int64_t lo, int64_t hi) {
    assert(hi == lo + 1);
    /* In this four-way rendezvous the submitting thread owns slice 3. */
    if (lo < 3) {
#if defined(__linux__)
        pthread_attr_t attributes;
        size_t size;
        assert(!pthread_getattr_np(pthread_self(), &attributes));
        assert(!pthread_attr_getstacksize(&attributes, &size));
        assert(!pthread_attr_destroy(&attributes));
        assert(size >= WORKER_STACK);
#elif defined(__APPLE__)
        assert(pthread_get_stacksize_np(pthread_self()) >= WORKER_STACK);
#endif
    }
    atomic_fetch_add(&arrived, 1);
    unsigned tries = 0;
    while (atomic_load(&arrived) < 4) backoff(&tries);
    mark(context, output, lo, hi);
}

static void transfer(const void *context, void *output, int64_t lo, int64_t hi) {
    (void)output;
    assert(hi == lo + 1);
    int64_t n = *(const int64_t *)context;
    if (lo == 0) {
        for (int64_t i = 0; i < n; ++i) assert(fast_rt_channel_send(i));
    } else {
        for (int64_t i = 0; i < n; ++i) {
            assert(fast_rt_channel_receive() == i);
            assert(fast_rt_channel_received());
        }
        assert(fast_rt_channel_receive() == 0 && !fast_rt_channel_received());
    }
}

static void batch_transfer(const void *context, void *output, int64_t lo, int64_t hi) {
    (void)output;
    assert(hi == lo + 1);
    int64_t n = *(const int64_t *)context;
    for (int64_t i = 0; i < n; ++i) {
        int64_t k = i % 4 + 1;
        if (!lo) assert(fast_rt_channel_batch(k, i, i+1, i+2, i+3));
        else {
            assert(fast_rt_channel_receive() == i && fast_rt_channel_received() == k);
            for (int64_t j = 1; j < k; ++j) assert(fast_rt_channel_lane(j) == i+j);
        }
    }
    if (lo)
        for (int i = 0; i < 2; ++i) assert(!fast_rt_channel_receive() && !fast_rt_channel_received());
}

/* Hold the first worker until the opposite end of its queue is stolen.
   Its reserved slice cannot be claimed by another participant. */
static _Atomic int blocked, stolen;
static void uneven(const void *ctx, void *out, int64_t lo, int64_t hi) {
    unsigned spins = 0;
    if (lo == 0) {
        atomic_store(&blocked, 1);
        while (!atomic_load(&stolen)) backoff(&spins);
    } else if (lo == 8) {
        while (!atomic_load(&blocked)) backoff(&spins);
    } else if (lo == 7) {
        atomic_store(&stolen, 1);
    }
    mark(ctx, out, lo, hi);
}

/* Hold the consumer until the producer has published a full ring.
   Return without draining any slots. The next scope must start empty. */
static _Atomic unsigned full_ring;
static void abandon(const void *ctx, void *out, int64_t lo, int64_t hi) {
    (void)ctx; (void)out; (void)hi;
    if (lo == 0) {
        for (int i = 0; i < (int)CHANNEL_SIZE; ++i) assert(fast_rt_channel_send(i));
        atomic_store(&full_ring, 1);
        assert(!fast_rt_channel_send(42));
    } else {
        unsigned spins = 0;
        while (!atomic_load(&full_ring)) backoff(&spins);
    }
}

static void topology_and_masks(void) {
    assert(!local_output(1, 0, -1, 65536) && !local_output(1, 1, 2, 100000));
    assert(local_output(1, 0, 3, 65536) && !local_output(1, 0, 3, 65535));
    assert(slice_count(4, 0) == 4 && slice_count(200, 0) == 2);
    assert(slice_count(2000, 0) == 4 && slice_count(1000000, 0) == 32);
    assert(slice_count(1000000, 1) == 8);
    assert(fast_rt_plan_workers(0, 8, 2) == 0 && fast_rt_plan_workers(65, 8, 3) == 65);
    assert(fast_rt_plan_workers(8, 16, 4) == (features.fixed ? 8 : 1));
    assert(fast_rt_plan_workers(8, 131072, 4) == (features.fixed ? 8 : 2));
    assert(fast_rt_plan_workers(8, INT64_MAX, 4) == 8);
    unsigned all = ~0u;
    assert(lane_count(0, all, ~0ULL) == 2);
    assert(lane_count(all, all, 2) == 2);
    assert(lane_count(all, 0, 6) == 2);
    assert(lane_count(all, all, 6) == 4);
    assert(lane_count(all, all & ~(1u<<17), 230) == 4);
    assert(lane_count(all, all, 230) == 8);
    Features none = runtime_features(0, 0, 0, 0, 0);
    assert(none.lanes == 2 && !none.rtm && !none.monitor);
    assert(!runtime_features(all, all, all, 1u<<11, ~0ULL).rtm);
    assert(!runtime_features(all, all & ~(1u<<11), all, 0, ~0ULL).rtm);
    assert(!runtime_features(all, all, all & ~(1u<<5), 0, ~0ULL).monitor);
    for (enum Affinity policy = PIN_COMPACT; policy <= PIN_SPREAD; ++policy) {
        for (unsigned n = 1; n <= 64; ++n) {
            uint64_t seen = 0;
            for (unsigned i = 0; i < n; ++i) {
                unsigned pos = placement_index(i, n, policy);
                assert(pos < n && !(seen & (UINT64_C(1) << pos)));
                seen |= UINT64_C(1) << pos;
            }
        }
    }
    for (unsigned i = 1; i <= 64; ++i) {
        assert(split(INT64_MAX, i, i) == INT64_MAX);
        for (unsigned j = 0; j < i; ++j)
            assert(split(INT64_MAX, j, i) < split(INT64_MAX, j+1, i));
    }
}

/* Synthetic topology exercises stealing decisions on single-node CI.
   No claims about physical page locality are inferred from this test. */
static void locality(void) {
    int64_t n = 192, values[192];
    Job job = {.participants = 4, .run = mark, .captures = &n};
    prepare_queue(&job.queues[0], 0, 65536);
    for (int j = 1; j < 4; ++j) {
        prepare_queue(&job.queues[j], 64*(j-1), 64);
        atomic_store(&job.queues[j].node, j == 1 ? 0 : j == 2 ? 1 : -1);
    }
    int saved = features.local;
    features.local = 1;
    steal_work(&job, 0, 0, values);
    unsigned reserved = 64/job.queues[1].parts;
    for (unsigned i = 0; i < 192; ++i)
        assert(atomic_load(&hits[i]) == (i >= reserved && i < 64));
    /* Unknown topology may drain any victim. The owners' reserved
       slices must still be present and every value computed once. */
    steal_work(&job, 0, -1, values);
    for (int j = 1; j < 4; ++j) run_slice(&job, &job.queues[j], 0, values);
    for (int i = 0; i < 192; ++i) assert(atomic_exchange(&hits[i], 0) == 1 && values[i] == n-i);
    features.local = saved;
}

static void series_oracle(void) {
    const uint64_t a = UINT64_C(0x8273412cedbadfed), b = ~UINT64_C(19), c = 441;
    uint64_t sum = 0;
    for (uint64_t i = 0; i < 65536; ++i) {
        assert(fast_rt_quadratic(i, c, a+b+c, 4*a+2*b+c) == sum);
        sum += (a*i+b)*i+c;
    }
    /* Precomputed with arbitrary precision, including binomial factors
       that would overflow a 64-bit intermediate before division. */
    assert(fast_rt_quadratic(INT64_MAX, c, a+b+c, 4*a+2*b+c) ==
           UINT64_C(13658501583661768262));
    assert(choose_high(INT64_MAX, 4) == UINT64_C(11529215046068469761));
    assert(choose_high(INT64_MAX, 5) == UINT64_C(16140901064495857663));
    assert(fast_rt_quartic(INT64_MAX, 0, 1, 16, 81, 256) == UINT64_C(4611686018427387903));
    sum = 0;
    for (uint64_t i = 0; i < 65536; ++i) {
        assert(fast_rt_quartic(i, 0, 1, 16, 81, 256) == sum);
        sum += i*i*i*i;
    }
}

int main(int argc, char **argv) {
    static int64_t values[8192];
    topology_and_masks();
    locality();
    series_oracle();
    int64_t n = 16;
    fast_rt_parallel(2, n, uneven, &n, values, 0);
    if (argc == 2 && strcmp(argv[1], "--policy") == 0) {
        /* Report the policy for a fully capable CPU on every CI host.
           The actual workload always runs with the real host's features. */
        Features max = runtime_features(~0u, ~0u, ~0u, 0, ~0ULL);
        assert(features.pin == max.pin && features.lanes <= max.lanes);
        assert(features.monitor <= max.monitor && features.rtm <= max.rtm);
        printf("%s %s %s %d\n", max.pin == PIN_OFF ? "off" :
               max.pin == PIN_COMPACT ? "compact" : "spread",
               max.monitor ? "umwait" : "off", max.rtm ? "rtm" : "off", max.lanes);
    }
    assert(atomic_load(&stolen));
    for (int i = 0; i < 16; ++i) assert(atomic_exchange(&hits[i], 0) == 1);
    n = 4;
    fast_rt_parallel(4, n, rendezvous, &n, values, 0);
    assert(atomic_load(&arrived) == 4);
    for (int i = 0; i < 4; ++i) assert(atomic_exchange(&hits[i], 0) == 1);
    for (int k = 0; k < 512; ++k) {
        n = (k * 3571) % 8192;
        fast_rt_parallel(1 + k % 8, n, mark, &n, values, 0);
        for (int64_t i = 0; i < n; ++i) {
            assert(atomic_exchange(&hits[i], 0) == 1);
            assert(values[i] == n - i);
        }
        if (k % 32 == 0) fast_rt_parallel(2, 2, transfer, &n, 0, 1);
    }
    fast_rt_parallel(2, 2, abandon, 0, 0, 1);
    n = 18007;
    fast_rt_parallel(2, 2, batch_transfer, &n, 0, 1);
    n = 0;
    fast_rt_parallel(2, 2, transfer, &n, 0, 1);
    /* Cross both the ring and 63-bit cursor boundary. */
    channel.write = channel.read = INDEX_MASK - 1;
    atomic_store(&channel.closed, 0);
    for (int i = 0; i < 5; ++i) {
        role = PRODUCER;
        assert(fast_rt_channel_batch(4, i, i-1, i-2, i-3));
        role = CONSUMER;
        assert(fast_rt_channel_receive() == i && fast_rt_channel_received() == 4);
        assert(fast_rt_channel_lane(3) == i-3);
    }
    role = OUTSIDE;
    fast_rt_parallel_shutdown();
    puts("parallel runtime OK");
}
