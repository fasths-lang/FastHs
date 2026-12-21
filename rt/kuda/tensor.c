// FastHs owns one KUDA context. Tensor IDs are checked against the live
// stack, never used as pointers. Reuse device storage across training steps
// on the same ordered stream, including when a step hasn't finished yet.
#include "tensor.h"
#include "mm.h"
#include "internal.h"
#include <kuda_sim.h>
#include <limits.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef void (*Range)(const void *, void *, int64_t, int64_t);
extern void fast_rt_parallel(int64_t, int64_t, Range, const void *, void *, int64_t);
extern void (*kuda_parallel)(int64_t, int64_t, Range, const void *, void *, int64_t);

enum { LIMIT = 1024 };
static Tensor slots[LIMIT];
static int used;
static Id generation;
static CUcontext ctx;
static CUmodule module;

void ku_check(CUresult r, const char *what) {
    if (!r)
        return;
    const char *reason;
    kuGetErrorString(r, &reason);
    char message[256];
    snprintf(message, sizeof message, "KUDA: %s failed (%d, %s)", what, r, reason);
    fast_rt_panic(message);
}

int64_t kh_gpu(void) {
    REQUIRE(ctx, "no active context");
    return kuda_be != kuda_backend_sim();
}
void fast_kuda_begin(void) {
    REQUIRE(!ctx, "nested withKUDA");
    CUresult init = kuInit(0);
    REQUIRE(init != KUDA_ERROR_INVALID_VALUE, "FASTHS_KUDA must be auto, cpu or cuda");
    REQUIRE(init != KUDA_ERROR_NO_DEVICE, "CUDA requested but no compatible device found");
    CHECK(init);
    CHECK(kuCtxCreate(&ctx, 0, 0));
    CHECK(kuModuleLoadData(&module, &kuda_sim_module_ops));
    kuda_parallel = fast_rt_parallel;
}
void kh_sync(void) { CHECK(kuCtxSynchronize()); }
void kh_end(void) {
    kh_sync();
    CHECK(kuCtxDestroy(ctx));
    memset(slots, 0, sizeof slots);
    used = 0;
    module = NULL;
    ctx = NULL;
    kuda_parallel = NULL;
}
void kh_name(char *out) {
    REQUIRE(ctx, "no active context");
    CHECK(kuDeviceGetName(out, 128, 0));
}

int64_t kh_mark(void) {
    REQUIRE(ctx, "no active context");
    return used;
}
void kh_rewind(int64_t mark) {
    REQUIRE(mark >= 0 && mark <= used, "invalid frame");
    used = mark;
}
Tensor *ku_tensor(int64_t rows, int64_t cols, int bf16) {
    REQUIRE(ctx, "no active context");
    REQUIRE(rows > 0 && cols > 0 && rows <= (INT_MAX - 127) / cols, "invalid matrix dimensions");
    REQUIRE(used < LIMIT, "too many live tensors, use withFrame");
    Tensor *t = slots + used;
    size_t size = rows * cols * (bf16 ? 2 : 4);
    if (t->capacity < size) {
        if (t->ptr)
            CHECK(kuMemFree(t->ptr));
        CHECK(kuMemAlloc(&t->ptr, size));
        t->capacity = size;
    }
    t->bf16 = bf16;
    t->rows = rows;
    t->cols = cols;
    REQUIRE(generation < INT64_MAX / LIMIT - 1, "tensor ID overflow");
    t->id = ++generation * LIMIT + used++;
    return t;
}
Tensor *ku_get(Id id) {
    REQUIRE(id > 0 && id % LIMIT < used && slots[id % LIMIT].id == id, "expired tensor");
    return slots + id % LIMIT;
}
static Tensor *fp(Id id) {
    Tensor *t = ku_get(id);
    REQUIRE(!t->bf16, "expected FP32 tensor");
    return t;
}
static Tensor *like(Tensor *x) { return ku_tensor(x->rows, x->cols, 0); }
static int count(Tensor *t) { return t->rows * t->cols; }
static Tensor *same(Tensor *t, Id id) {
    Tensor *b = fp(id);
    REQUIRE(b->rows == t->rows && b->cols == t->cols, "matrix shapes differ");
    return b;
}
int64_t kh_rows(Id id) { return ku_get(id)->rows; }
int64_t kh_cols(Id id) { return ku_get(id)->cols; }
Id kh_alloc(int64_t m, int64_t n) {
    Tensor *t = ku_tensor(m, n, 0);
    CHECK(kuMemsetD32(t->ptr, 0, count(t)));
    return t->id;
}
void kh_upload(Id id, const float *p, int64_t n) {
    Tensor *t = fp(id);
    REQUIRE(n == count(t), "upload length mismatch");
    CHECK(kuMemcpyHtoD(t->ptr, p, n * 4));
}
void kh_download(Id id, float *p, int64_t n) {
    Tensor *t = fp(id);
    REQUIRE(n == count(t), "download length mismatch");
    CHECK(kuMemcpyDtoH(p, t->ptr, n * 4));
}
// Seeded uniform initialisation. Fill in chunks to bound host memory.
Id kh_uniform(int64_t m, int64_t n, int64_t seed, float scale) {
    Tensor *t = ku_tensor(m, n, 0);
    uint32_t rng = seed;
    float chunk[4096];
    for (int64_t i = 0; i < count(t); i += 4096) {
        int size = count(t) - i < 4096 ? count(t) - i : 4096;
        for (int j = 0; j < size; ++j) {
            rng = 1664525u * rng + 1013904223u;
            chunk[j] = ((rng >> 8) * 0x1p-23f - 1.0f) * scale;
        }
        CHECK(kuMemcpyHtoD(t->ptr + 4 * i, chunk, size * 4));
    }
    return t->id;
}

static CUfunction kernel(const char *name) {
    CUfunction f;
    CHECK(kuModuleGetFunction(&f, module, name));
    return f;
}
void ku_run(const char *name, int grid, int block, void **args) {
    ku_check(kuLaunchKernel(kernel(name), grid, 1, 1, block, 1, 1, 0, NULL, args, NULL), name);
}
static void launch_mm(CUdeviceptr a, CUdeviceptr b, CUdeviceptr c, int m, int n, int k, int flags,
                      int batch, CUdeviceptr bias) {
    REQUIRE(m <= 65535 * 16, "too many matrix rows");
    void *args[] = {&a, &b, &c, &m, &n, &k, &flags};
    if (KU_MM_MICRO(m,n,k,flags,batch)) {
        int count = batch*m*n;
        void *linear[] = {&a, &b, &c, &m, &n, &k, &bias, &count};
        ku_run("mm_micro", 1 + (count - 1) / 128, 128, linear);
        return;
    }
    if (bias)
        args[6] = &bias;
    int tile = KU_MM_TILE(m,n,k,flags,batch);
    CHECK(kuLaunchKernel(kernel(bias ? "mm_bias_relu" : "mm"), 1 + (n - 1) / tile, 1 + (m - 1) / tile, batch, 16, 16, 1, 0, NULL, args,
                         NULL));
}
void ku_mm(CUdeviceptr a, CUdeviceptr b, CUdeviceptr c, int m, int n, int k, int flags) {
    launch_mm(a, b, c, m, n, k, flags, 1, 0);
}
static void batch_product(int64_t batch, Id x, Id y, Id dest, Tensor *bias) {
    Tensor *a = fp(x), *b = fp(y), *c = fp(dest);
    REQUIRE(batch >= 1 && batch <= 65535, "invalid matmul batch size");
    REQUIRE(a->rows % batch == 0 && b->rows == batch * a->cols, "invalid matmul batch shape");
    REQUIRE(c->rows == a->rows && c->cols == b->cols && c != a && c != b, "invalid matmul output");
    REQUIRE(!bias || (bias != c && bias->rows == 1 && bias->cols == b->cols), "invalid bias vector");
    launch_mm(a->ptr, b->ptr, c->ptr, a->rows / batch, b->cols, a->cols, 0, batch, bias ? bias->ptr : 0);
}
void kh_mm_batch(int64_t batch, Id x, Id y, Id dest) {
    batch_product(batch, x, y, dest, NULL);
}
void kh_mm_bias_relu(int64_t batch, Id x, Id y, Id bias, Id dest) {
    batch_product(batch, x, y, dest, fp(bias));
}
Id kh_mm(Id x, Id y, int64_t flags, Id dest) {
    Tensor *a = fp(x), *b = ku_get(y);
    REQUIRE(flags >= 0 && flags < 4, "invalid transpose");
    int m = flags & 1 ? a->cols : a->rows;
    int k = flags & 1 ? a->rows : a->cols;
    int n = flags & 2 ? b->rows : b->cols;
    REQUIRE(k == (flags & 2 ? b->cols : b->rows), "matmul inner dimension mismatch");
    Tensor *c = dest ? fp(dest) : ku_tensor(m, n, 0);
    REQUIRE(c->rows == m && c->cols == n && c != a && c != b, "invalid matmul output");
    ku_mm(a->ptr, b->ptr, c->ptr, m, n, k, flags | (b->bf16 ? 4 : 0));
    return c->id;
}
Id kh_binary(int64_t op, Id x, Id y) {
    static const char *names[] = {"vec_add", "vec_mul", "silu_mul", "sigmoid_mul"};
    REQUIRE(op >= 0 && op < 4, "unknown operator");
    Tensor *a = fp(x), *b = same(a, y), *c = like(a);
    int n = count(a);
    void *args[] = {&a->ptr, &b->ptr, &c->ptr, &n};
    ku_run(names[op], BLOCKS(n), 128, args);
    return c->id;
}
Id kh_softmax(Id x) {
    Tensor *a = fp(x), *b = like(a);
    RUN(softmax, a->rows, 128, &a->ptr, &b->ptr, &a->rows, &a->cols);
    return b->id;
}
void kh_mask(Id x, float scale) {
    Tensor *a = fp(x);
    REQUIRE(a->rows == a->cols, "expected square attention scores");
    RUN(scaled_causal, BLOCKS(count(a)), 128, &a->ptr, &a->rows, &scale);
}
Id kh_softmax_back(Id x, Id dy, float scale) {
    Tensor *a = fp(x), *g = same(a, dy), *b = like(a);
    RUN(softmax_backward, BLOCKS(a->rows), 128, &a->ptr, &g->ptr, &b->ptr, &a->rows, &a->cols, &scale);
    return b->id;
}
Id kh_rms(Id x, Id weight, Id dy) {
    Tensor *a = fp(x), *w = fp(weight), *b = like(a);
    REQUIRE(w->rows == 1 && w->cols == a->cols, "invalid RMS scale");
    if (dy) {
        Tensor *g = same(a, dy);
        RUN(rms_backward, BLOCKS(a->rows), 128, &a->ptr, &w->ptr, &g->ptr, &b->ptr, &a->rows, &a->cols,
            F32(1e-6f));
    } else {
        RUN(rmsnorm, a->rows, 128, &a->ptr, &w->ptr, &b->ptr, &a->rows, &a->cols, F32(1e-6f));
    }
    return b->id;
}
void kh_silu_back(Id x, Id y, Id dy, Id dx, Id du) {
    Tensor *a = fp(x), *b = same(a, y), *g = same(a, dy), *p = same(a, dx), *q = same(a, du);
    RUN(silu_backward, BLOCKS(count(a)), 128, &a->ptr, &b->ptr, &g->ptr, &p->ptr, &q->ptr,
        I32(count(a)));
}
static Tensor *labels(Tensor *a, Id targets) {
    Tensor *y = fp(targets);
    REQUIRE(y->rows == a->rows && y->cols == 1 && a->cols <= (1 << 24), "invalid label shape");
    return y;
}
Id kh_metrics(Id logits, Id targets) {
    Tensor *a = fp(logits), *y = labels(a, targets), *out = ku_tensor(a->rows, 2, 0);
    RUN(metrics, a->rows, 128, &a->ptr, &y->ptr, &out->ptr, &a->rows, &a->cols);
    return out->id;
}
Id kh_ce_back(Id logits, Id targets) {
    Tensor *a = fp(kh_softmax(logits)), *y = labels(a, targets);
    RUN(ce_backward, BLOCKS(count(a)), 128, &a->ptr, &y->ptr, &a->rows, &a->cols);
    return a->id;
}
void kh_adam(Id param, Id grad, Id m, Id v, int64_t step, float lr) {
    Tensor *p = fp(param), *g = same(p, grad), *a = same(p, m), *b = same(p, v);
    REQUIRE(p != a && p != b && a != b && p != g && g != a && g != b, "aliased Adam buffers");
    REQUIRE(step > 0 && lr > 0 && isfinite(lr), "bad Adam step or learning rate");
    float bc1 = 1 - pow(0.9, step), bc2 = 1 - pow(0.999, step);
    RUN(adam_update, BLOCKS(count(p)), 128, &p->ptr, &g->ptr, &a->ptr, &b->ptr, I32(count(p)), &lr, &bc1,
        &bc2);
}

// Return cached scratch slots to the driver at a model phase boundary.
void kh_trim(void) {
    for (int i = used; i < LIMIT; ++i) {
        if (slots[i].ptr)
            CHECK(kuMemFree(slots[i].ptr));
        slots[i] = (Tensor){0};
    }
}

// Ordered FP32 tensors with shape checks. Keep transfers bounded, even for
// larger models. This is a weight checkpoint, not an optimizer snapshot.
void kh_checkpoint(const char *path, const Id *ids, int64_t n, int64_t load) {
    REQUIRE(n > 0 && n <= LIMIT, "bad checkpoint tensor count");
    FILE *file = fopen(path, load ? "rb" : "wb");
    REQUIRE(file, "cannot open checkpoint");
    uint32_t header[] = {0x314b4846, n}; // FHK1 (little endian)
    float buf[4096];
    for (int i = -1; i < n; ++i) {
        Tensor *t = i < 0 ? NULL : fp(ids[i]);
        if (t) {
            header[0] = t->rows;
            header[1] = t->cols;
        }
        if (load) {
            uint32_t got[2];
            REQUIRE(fread(got, 1, 8, file) == 8 && !memcmp(got, header, 8),
                    "bad checkpoint header or shape");
        } else
            REQUIRE(fwrite(header, 1, 8, file) == 8, "checkpoint write failed");
        if (!t)
            continue;
        for (int64_t j = 0; j < count(t); j += 4096) {
            size_t size = count(t) - j < 4096 ? count(t) - j : 4096;
            if (load) {
                REQUIRE(fread(buf, 4, size, file) == size, "truncated checkpoint");
                CHECK(kuMemcpyHtoD(t->ptr + j * 4, buf, size * 4));
            } else {
                CHECK(kuMemcpyDtoH(buf, t->ptr + j * 4, size * 4));
                REQUIRE(fwrite(buf, 4, size, file) == size, "checkpoint write failed");
            }
        }
    }
    if (load)
        REQUIRE(fgetc(file) == EOF && !ferror(file), "unexpected checkpoint tail");
    REQUIRE(!fclose(file), "cannot close checkpoint");
}
