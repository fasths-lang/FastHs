/* Two controls for the same TSan build. The relaxed flag lets the worker
   finish its first access before the main access starts. It deliberately
   supplies no happens-before edge. Release/acquire supplies that edge. */
#include <pthread.h>
#include <sched.h>
#include <stdatomic.h>
#include <string.h>

static _Alignas(64) volatile int shared;
static _Alignas(64) atomic_int ready;

static void *writer(void *arg) {
    int ordered = *(int *)arg;
    shared = 1;
    if (ordered)
        atomic_store_explicit(&ready, 1, memory_order_release);
    else
        atomic_store_explicit(&ready, 1, memory_order_relaxed);
    return 0;
}

int main(int argc, char **argv) {
    pthread_t thread;
    int ordered = argc == 2 && !strcmp(argv[1], "ordered");
    if (argc != 1 && !ordered) return 2;
    if (pthread_create(&thread, 0, writer, &ordered)) return 3;
    if (ordered) {
        while (!atomic_load_explicit(&ready, memory_order_acquire)) sched_yield();
    } else {
        while (!atomic_load_explicit(&ready, memory_order_relaxed)) sched_yield();
    }
    shared = 2;
    return pthread_join(thread, 0) ? 4 : 0;
}
