/* Driver for the actual rt/parallel.o channel, with endpoint clocks and
   a second queue using C11 atomics on the same two runtime threads. */
#define _GNU_SOURCE
#include <inttypes.h>
#include <pthread.h>
#include <sched.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <time.h>

extern int64_t fast_rt_channel_send(int64_t);
extern int64_t fast_rt_channel_receive(void);
extern int64_t fast_rt_channel_received(void);
extern void fast_rt_parallel(int64_t, int64_t,
    void (*)(const void *, void *, int64_t, int64_t), const void *, void *, int64_t);
extern void fast_rt_parallel_shutdown(void);
_Noreturn void fast_rt_panic(const char *s) { fprintf(stderr, "%s\n", s); abort(); }

enum { N = 1000000, K = 10, CAP = 1024 };
typedef struct {
    _Alignas(64) _Atomic unsigned ready;
    int64_t payload;
} Slot;
static Slot slots[CAP];
static uint64_t sent[N/K], elapsed[N/K];
static int offset, other;
static uint64_t checksum;

static uint64_t now(void) {
    struct timespec t;
    if (clock_gettime(CLOCK_MONOTONIC, &t)) abort();
    return (uint64_t)t.tv_sec*1000000000 + t.tv_nsec;
}

static void run(const void *inputs, void *out, int64_t id, int64_t end) {
    (void)inputs; (void)out;
    if (id < 0 || id > 1 || end != id + 1) abort();
    cpu_set_t set;
    CPU_ZERO(&set);
    CPU_SET(2+id, &set);
    if (pthread_setaffinity_np(pthread_self(), sizeof set, &set)) abort();
    if (id == 0) {
        for (int i=0; i<N; ++i) {
            if (i%K == offset) sent[i/K] = now();
            if (other) {
                Slot *slot = &slots[i%CAP];
                while (atomic_load_explicit(&slot->ready, memory_order_acquire)) __builtin_ia32_pause();
                slot->payload = i;
                atomic_store_explicit(&slot->ready, 1, memory_order_release);
            } else if (!fast_rt_channel_send(i)) abort();
        }
    } else {
        uint64_t sum = 0;
        for (int i=0; i<N; ++i) {
            int64_t msg;
            if (other) {
                Slot *slot = &slots[i%CAP];
                while (!atomic_load_explicit(&slot->ready, memory_order_acquire)) __builtin_ia32_pause();
                msg = slot->payload;
                atomic_store_explicit(&slot->ready, 0, memory_order_release);
            } else {
                msg = fast_rt_channel_receive();
                if (fast_rt_channel_received() != 1) abort();
            }
            if (i%K == offset) {
                uint64_t finish = now();
                if (finish < sent[i/K]) abort();
                elapsed[i/K] = finish-sent[i/K];
            }
            if (msg != i) abort();
            sum += (uint64_t)msg;
        }
        if (!other) {
            (void)fast_rt_channel_receive();
            if (fast_rt_channel_received()) abort();
        }
        checksum = sum;
    }
}

int main(void) {
    while (scanf("%d %d", &other, &offset) == 2) {
        if (offset < -1 || offset >= K || other < 0 || other > 1) return 2;
        checksum = 0;
        uint64_t start = now();
        fast_rt_parallel(2, 2, run, NULL, NULL, 1);
        uint64_t summary[] = {now()-start, checksum};
        if (checksum != UINT64_C(499999500000)) abort();
        if (fwrite(summary, sizeof(uint64_t), 2, stdout) != 2) return 1;
        if (offset >= 0 && fwrite(elapsed, sizeof(uint64_t), N/K, stdout) != N/K) return 1;
        if (fflush(stdout)) return 1;
    }
    fast_rt_parallel_shutdown();
    return ferror(stdin) != 0;
}
