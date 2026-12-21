// Repeated non-blocking H2D -> D2D + kernel -> D2H with three in-flight slots.
#include "async.h"
#include <kuda_sim.h>
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#define EXPECT(call, want) do { CUresult status = (call); if (status != (want)) { \
    fprintf(stderr, "line %d: %s returned %d, expected %d\n", __LINE__, #call, status, want); \
    exit(1); } } while (0)
#define CHECK(call) EXPECT(call, KUDA_SUCCESS)

enum { SLOTS = 3, STEPS = 48, N = 65539, BYTES = N * sizeof(float) };
typedef struct {
    void *input, *output;
    CUdeviceptr a, b;
    CUevent start, ready, done, received;
} Slot;

static float sample(int step, int i) { return (float)(step * N + i - N/2); }

static void verify(Slot *slot, int step) {
    CHECK(kuEventSynchronize(slot->received));
    CHECK(kuEventQuery(slot->done));
    float *out = slot->output;
    for (int i = 0; i < N; ++i)
        if (out[i] != 2.0f * sample(step, i)) {
            fprintf(stderr, "bad transfer at step %d lane %d\n", step, i);
            exit(1);
        }
    float a, b, c, d;
    CHECK(kuEventElapsedTime(&a, slot->start, slot->ready));
    CHECK(kuEventElapsedTime(&b, slot->ready, slot->done));
    CHECK(kuEventElapsedTime(&c, slot->done, slot->received));
    CHECK(kuEventElapsedTime(&d, slot->start, slot->received));
    if (!(a >= 0 && b >= 0 && c >= 0 && d >= 0 && isfinite(d)))
        exit(1);
    printf("timeline_ms,%d,%.7f,%.7f,%.7f,%.7f\n", step, a, b, c, d);
}

int main(void) {
    CUcontext ctx;
    CUmodule mod;
    CUfunction add;
    CUstream upload, compute, download;
    Slot slots[SLOTS];
    char name[128];
    CHECK(kuInit(0));
    CHECK(kuDeviceGetName(name, sizeof name, 0));
    puts(name);
    CHECK(kuCtxCreate(&ctx, 0, 0));
    CHECK(kuModuleLoadData(&mod, &kuda_sim_module_ops));
    CHECK(kuModuleGetFunction(&add, mod, "vec_add"));
    CHECK(kuStreamCreate(&upload, KU_STREAM_NON_BLOCKING));
    CHECK(kuStreamCreate(&compute, KU_STREAM_NON_BLOCKING));
    CHECK(kuStreamCreate(&download, KU_STREAM_NON_BLOCKING));
    size_t avail, total;
    CHECK(kuMemGetInfo(&avail, &total));
    if (!avail || avail > total || total > SIZE_MAX / 1024)
        return 1;
    // Request an impossible single allocation. No fill or memory pressure loop.
    CUdeviceptr huge;
    EXPECT(kuMemAlloc(&huge, 1024 * total), KUDA_ERROR_OUT_OF_MEMORY);
    printf("rejected_bytes,%zu,capacity,%zu\n", 1024 * total, total);
    EXPECT(kuMemAllocHost_v2(NULL, BYTES), KUDA_ERROR_INVALID_VALUE);
    EXPECT(kuMemFreeHost(NULL), KUDA_ERROR_INVALID_VALUE);
    for (int i = 0; i < SLOTS; ++i) {
        Slot *s = &slots[i];
        CHECK(kuMemAllocHost_v2(&s->input, BYTES));
        CHECK(kuMemAllocHost_v2(&s->output, BYTES));
        CHECK(kuMemAlloc(&s->a, BYTES));
        CHECK(kuMemAlloc(&s->b, BYTES));
        CHECK(kuEventCreate(&s->start, 0));
        CHECK(kuEventCreate(&s->ready, 0));
        CHECK(kuEventCreate(&s->done, 0));
        CHECK(kuEventCreate(&s->received, 0));
    }
    EXPECT(kuMemcpyHtoDAsync_v2(0, slots[0].input, BYTES, upload), KUDA_ERROR_INVALID_VALUE);
    EXPECT(kuMemcpyDtoHAsync_v2(NULL, slots[0].b, BYTES, download), KUDA_ERROR_INVALID_VALUE);
    EXPECT(kuMemcpyDtoDAsync_v2(slots[0].b, 0, BYTES, compute), KUDA_ERROR_INVALID_VALUE);
    for (int t = 0; t < STEPS + SLOTS; ++t) {
        Slot *s = &slots[t % SLOTS];
        if (t >= SLOTS)
            verify(s, t - SLOTS);
        if (t >= STEPS)
            continue;
        float *input = s->input;
        for (int i = 0; i < N; ++i)
            input[i] = sample(t, i);
        int n = N;
        void *args[] = {&s->a, &s->b, &s->b, &n};
        CHECK(kuEventRecord(s->start, upload));
        CHECK(kuMemcpyHtoDAsync_v2(s->a, s->input, BYTES, upload));
        CHECK(kuEventRecord(s->ready, upload));
        CHECK(kuStreamWaitEvent(compute, s->ready, 0));
        CHECK(kuMemcpyDtoDAsync_v2(s->b, s->a, BYTES, compute));
        CHECK(kuLaunchKernel(add, (N+127)/128, 1, 1, 128, 1, 1, 0, compute, args, NULL));
        CHECK(kuEventRecord(s->done, compute));
        CHECK(kuStreamWaitEvent(download, s->done, 0));
        CHECK(kuMemcpyDtoHAsync_v2(s->output, s->b, BYTES, download));
        CHECK(kuEventRecord(s->received, download));
    }
    CHECK(kuStreamDestroy(upload));
    EXPECT(kuMemcpyHtoDAsync_v2(slots[0].a, slots[0].input, BYTES, upload), KUDA_ERROR_INVALID_HANDLE);
    CHECK(kuStreamDestroy(compute));
    CHECK(kuStreamDestroy(download));
    for (int i = 0; i < SLOTS; ++i) {
        Slot *s = &slots[i];
        CHECK(kuEventDestroy(s->start));
        CHECK(kuEventDestroy(s->ready));
        CHECK(kuEventDestroy(s->done));
        CHECK(kuEventDestroy(s->received));
        CHECK(kuMemFree(s->a));
        CHECK(kuMemFree(s->b));
        CHECK(kuMemFreeHost(s->input));
        CHECK(kuMemFreeHost(s->output));
    }
    CHECK(kuModuleUnload(mod));
    CHECK(kuCtxDestroy(ctx));
    puts("KUDA asynchronous transfers, event dependencies and allocation recovery passed");
    return 0;
}
