// Execute just the last active thread of the actual GPU branch on the host.
// A sparse mapping lets UBSan check the exit increment without a large device.
#define _GNU_SOURCE
#include <stdint.h>
#include <stdio.h>
#include <sys/mman.h>
#define __global__
static struct { unsigned x; } gridDim, blockIdx, blockDim, threadIdx;
typedef struct { float x, y, z, w; } float4;
static float4 make_float4(float x, float y, float z, float w) {
    return (float4){x, y, z, w};
}
#include "vec_add.cu"
#include "vec_mul.cu"

int main(void) {
    const int n = (1 << 30) + 1;
    const size_t size = (size_t)n * sizeof(float);
    float *a = mmap(NULL, size, PROT_READ | PROT_WRITE,
                    MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
    if (a == MAP_FAILED) {
        perror("sparse vector");
        return 1;
    }
    blockDim.x = 128;
    blockIdx.x = (n - 1) / 128;
    gridDim.x = blockIdx.x + 1;
    threadIdx.x = (n - 1) % 128;
    a[0] = 7;
    a[n - 1] = 3;
    vec_add(a, a, a, n);
    if (a[n - 1] != 6) return 1;
    vec_mul(a, a, a, n);
    if (a[0] != 7 || a[n - 1] != 36 || munmap(a, size)) return 1;
    puts("KUDA host UBSan last thread n=1073741825 OK");
    return 0;
}
