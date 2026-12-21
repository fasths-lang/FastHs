#include <kuda_sim.h>
#include <stdint.h>
#include <string.h>
#include <unistd.h>

static void cpu_mm(const float *, const float *, float *, int, int, int, int);
#define KUDA_SIM
#include "kernels.cu"
#include "descriptors.inc"

const struct kuda_sim_module kuda_sim_module_ops = {KUDA_SIM_MODULE_MAGIC, sizeof(ops) / sizeof(ops[0]),
                                                    ops};

// Plain C clients need no FastHs runtime. The FastHs binding supplies
// its scoped worker pool for the matrix kernel.
typedef void (*Range)(const void *, void *, int64_t, int64_t);
void (*kuda_parallel)(int64_t, int64_t, Range, const void *, void *, int64_t);
typedef struct {
    const float *a, *b;
    int m, n, k, flags;
} MatrixJob;

static void rows(const void *job, void *out, int64_t lo, int64_t hi) {
    const MatrixJob *p = job;
    int n = p->n, k = p->k;
    int i = lo;
    // Reuse each contiguous slice of B across four output rows. Only
    // split on a row boundary and leave the reduction order unchanged.
    if (p->flags == 0 && n >= 16) {
        for (; i <= hi-4; i += 4) {
            float *restrict c0 = (float *)out + i*n;
            float *restrict c1 = (float *)out + (i+1)*n;
            float *restrict c2 = (float *)out + (i+2)*n;
            float *restrict c3 = (float *)out + (i+3)*n;
            memset(c0, 0, n*sizeof(float));
            memset(c1, 0, n*sizeof(float));
            memset(c2, 0, n*sizeof(float));
            memset(c3, 0, n*sizeof(float));
            for (int t = 0; t < k; ++t) {
                const float *b = p->b + t*n;
                float a0 = p->a[i*k+t], a1 = p->a[(i+1)*k+t];
                float a2 = p->a[(i+2)*k+t], a3 = p->a[(i+3)*k+t];
                for (int j = 0; j < n; ++j) {
                    c0[j] += a0 * b[j];
                    c1[j] += a1 * b[j];
                    c2[j] += a2 * b[j];
                    c3[j] += a3 * b[j];
                }
            }
        }
    }
    for (; i < hi; ++i) {
        float *restrict c = (float *)out + i * n;
        memset(c, 0, n * sizeof(float));
        for (int t = 0; t < k; ++t) {
            float a = p->a[(p->flags & 1) ? t * p->m + i : i * k + t];
            if (!(p->flags & 6)) {
                const float *b = p->b + t * n;
                for (int j = 0; j < n; ++j)
                    c[j] += a * b[j];
            } else {
                for (int j = 0; j < n; ++j) {
                    int ix = (p->flags & 2) ? j * k + t : t * n + j;
                    c[j] += a * ((p->flags & 4) ? bf(p->b, ix) : p->b[ix]);
                }
            }
        }
    }
}

static void cpu_mm(const float *a, const float *b, float *c, int m, int n, int k, int flags) {
    MatrixJob job = {a, b, m, n, k, flags};
    if (kuda_parallel && (int64_t)m * n * k >= 1000000) {
        long workers = sysconf(_SC_NPROCESSORS_ONLN);
        if (workers < 1)
            workers = 1;
        if (workers > 64)
            workers = 64;
        // Avoid starting a full pool for a short reduction.
        int64_t useful = 1 + ((int64_t)m * n * k - 1) / 262144;
        if (workers > useful)
            workers = useful;
        kuda_parallel(workers, m, rows, &job, c, 0);
    } else
        rows(&job, c, 0, m);
}
