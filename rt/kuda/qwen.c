// Text-only Qwen3.5-2B prefill. All projections use the original BF16 bit
// patterns. Keep activations, recurrent state and reductions in FP32.
#include "tensor.h"
#include <math.h>
#include <stdio.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/stat.h>

typedef CUdeviceptr P;
enum { D = 2048, FF = 6144, V = 248320, LAYERS = 24, MAX_T = 128 };
typedef struct {
    P in, post, gate, up, down;
    union {
        struct {
            P q, k, v, o, qn, kn;
        } att;
        struct {
            P qkv, z, a, b, out, conv, norm, dt, decay;
        } delta;
    };
} Layer;
typedef struct {
    FILE *plan;
    const unsigned char *data;
    size_t bytes;
} Source;

static void read_exact(FILE *f, void *buf, size_t n) {
    REQUIRE(fread(buf, 1, n, f) == n, "truncated Qwen plan");
}

// The preparation script validates names, shapes, types and the model hash.
// Bounds and tensor sizes are independently checked here before any copy.
static const void *span(Source *s, size_t bytes) {
    uint64_t pair[2];
    read_exact(s->plan, pair, sizeof pair);
    REQUIRE(pair[1] == bytes && pair[0] <= s->bytes && bytes <= s->bytes - pair[0] && !(pair[0] & 3),
            "bad safetensors offset or size");
    return s->data + pair[0];
}
static Tensor *matrix(Source *s, int rows, int cols) {
    Tensor *t = ku_tensor(rows, cols, 1);
    size_t bytes = (size_t)rows * cols * 2;
    CHECK(kuMemcpyHtoD(t->ptr, span(s, bytes), bytes));
    return t;
}
enum Transform { RAW_BF, RMS, RAW_FLOAT, DECAY };
static Tensor *vector(Source *s, int n, enum Transform op) {
    Tensor *t = ku_tensor(1, n, 0);
    float tmp[FF * 4];
    REQUIRE(n <= FF * 4, "oversized Qwen vector");
    if (op == RAW_FLOAT || op == DECAY) {
        memcpy(tmp, span(s, n * 4), n * 4);
        if (op == DECAY)
            for (int i = 0; i < n; ++i)
                tmp[i] = -expf(tmp[i]);
    } else {
        const uint16_t *bf = span(s, n * 2);
        for (int i = 0; i < n; ++i) {
            uint32_t word = (uint32_t)bf[i] << 16;
            memcpy(tmp + i, &word, 4);
            if (op == RMS)
                tmp[i] += 1;
        }
    }
    CHECK(kuMemcpyHtoD(t->ptr, tmp, n * 4));
    return t;
}

static void read_layer(Source *s, Layer *l, int full) {
    l->in = vector(s, D, RMS)->ptr;
    l->post = vector(s, D, RMS)->ptr;
    l->gate = matrix(s, FF, D)->ptr;
    l->up = matrix(s, FF, D)->ptr;
    l->down = matrix(s, D, FF)->ptr;
    if (full) {
        l->att.q = matrix(s, 2 * D, D)->ptr;
        l->att.k = matrix(s, 512, D)->ptr;
        l->att.v = matrix(s, 512, D)->ptr;
        l->att.o = matrix(s, D, D)->ptr;
        l->att.qn = vector(s, 256, RMS)->ptr;
        l->att.kn = vector(s, 256, RMS)->ptr;
    } else {
        l->delta.qkv = matrix(s, FF, D)->ptr;
        l->delta.z = matrix(s, D, D)->ptr;
        l->delta.a = matrix(s, 16, D)->ptr;
        l->delta.b = matrix(s, 16, D)->ptr;
        l->delta.out = matrix(s, D, D)->ptr;
        l->delta.conv = vector(s, FF * 4, RAW_BF)->ptr;
        l->delta.norm = vector(s, 128, RAW_FLOAT)->ptr;
        l->delta.dt = vector(s, 16, RAW_BF)->ptr;
        l->delta.decay = vector(s, 16, DECAY)->ptr;
    }
}

static P temp(int rows, int cols) { return ku_tensor(rows, cols, 0)->ptr; }
static void norm(P src, P w, P dst, int rows, int cols) {
    RUN(rmsnorm, rows, 128, &src, &w, &dst, &rows, &cols, F32(1e-6f));
}
static void project(P src, P w, P dst, int t, int n) { ku_mm(src, w, dst, t, n, D, 2 | 4); }

static void full_attention(Layer *l, P x, P out, int t) {
    P pair = temp(t, 2 * D), q = temp(t, D), gate = temp(t, D);
    P k = temp(t, 512), v = temp(t, 512), scores = temp(t * 8, t), p = temp(t * 8, t);
    project(x, l->att.q, pair, t, 2 * D);
    project(x, l->att.k, k, t, 512);
    project(x, l->att.v, v, t, 512);
    RUN(unpack_qgate, BLOCKS(t * D), 128, &pair, &q, &gate, I32(t * D), I32(256));
    norm(q, l->att.qn, q, t * 8, 256);
    norm(k, l->att.kn, k, t * 2, 256);
    RUN(rope_neox_part, BLOCKS(t * 8 * 32), 128, &q, I32(t * 8), I32(256), I32(8), I32(0), F32(1e7f),
        I32(64));
    RUN(rope_neox_part, BLOCKS(t * 2 * 32), 128, &k, I32(t * 2), I32(256), I32(2), I32(0), F32(1e7f),
        I32(64));
    RUN(gqa_scores, BLOCKS(t * 8 * t), 128, &q, &k, &scores, &t);
    RUN(softmax, t * 8, 128, &scores, &p, I32(t * 8), &t);
    RUN(gqa_out, BLOCKS(t * D), 128, &p, &v, &q, &t);
    RUN(sigmoid_mul, BLOCKS(t * D), 128, &q, &gate, &q, I32(t * D));
    project(q, l->att.o, out, t, D);
}

static void linear_attention(Layer *l, P x, P out, int t) {
    P qkv = temp(t, FF), z = temp(t, D), a = temp(t, 16), b = temp(t, 16);
    P conv = temp(FF, 3), state = temp(D, 128), y = temp(t, D);
    project(x, l->delta.qkv, qkv, t, FF);
    project(x, l->delta.z, z, t, D);
    project(x, l->delta.a, a, t, 16);
    project(x, l->delta.b, b, t, 16);
    CHECK(kuMemsetD32(conv, 0, FF * 3));
    CHECK(kuMemsetD32(state, 0, D * 128));
    // The upstream convolution kernel admits at most eight tokens per call.
    for (int i = 0; i < t; i += 8) {
        P slice = qkv + i * FF * 4;
        RUN(ssm_conv_silu, BLOCKS(FF), 128, &slice, &conv, &l->delta.conv, &slice, PTR(0),
            I32(t - i < 8 ? t - i : 8), I32(FF), I32(4));
    }
    RUN(gdn_step, BLOCKS(D), 128, &qkv, &a, &b, &l->delta.dt, &l->delta.decay, &state, &y, PTR(0), &t,
        I32(16), I32(16), I32(128), F32(1e-6f));
    norm(y, l->delta.norm, y, t * 16, 128);
    RUN(silu_mul, BLOCKS(t * D), 128, &z, &y, &y, I32(t * D));
    project(y, l->delta.out, out, t, D);
}

// Cache exactly the inputs required by LoRA on the final down_proj:
// the gated MLP features and the frozen residual output before final RMSNorm.
static void prefill(Layer *layers, P embed, const float *prompt, int t, P features, P base) {
    int mark = kh_mark();
    P ids = temp(1, t), x = temp(t, D), h = temp(t, D), y = temp(t, D);
    P g = temp(t, FF), u = temp(t, FF);
    CHECK(kuMemcpyHtoD(ids, prompt, t * 4));
    RUN(embed_bf16, BLOCKS(t * D), 128, &embed, &ids, &x, I32(t * D));
    for (int i = 0; i < LAYERS; ++i) {
        Layer *l = layers + i;
        norm(x, l->in, h, t, D);
        int scratch = kh_mark();
        if (i % 4 == 3)
            full_attention(l, h, y, t);
        else
            linear_attention(l, h, y, t);
        kh_rewind(scratch);
        RUN(vec_add, BLOCKS(t * D), 128, &x, &y, &x, I32(t * D));
        norm(x, l->post, h, t, D);
        project(h, l->gate, g, t, FF);
        project(h, l->up, u, t, FF);
        RUN(silu_mul, BLOCKS(t * FF), 128, &g, &u, &g, I32(t * FF));
        ku_mm(g, l->down, y, t, D, FF, 2 | 4);
        RUN(vec_add, BLOCKS(t * D), 128, &x, &y, &x, I32(t * D));
    }
    CHECK(kuMemcpyDtoD(features, g + (t - 1) * FF * 4, FF * 4));
    CHECK(kuMemcpyDtoD(base, x + (t - 1) * D * 4, D * 4));
    kh_rewind(mark);
}

typedef struct {
    Tensor *features, *base, *labels;
} Batch;
static Batch batch(unsigned n) {
    REQUIRE(n && n <= 64, "Qwen split must contain 1..64 samples");
    Batch b = {ku_tensor(n, FF, 0), ku_tensor(n, D, 0), ku_tensor(n, 1, 0)};
    return b;
}
static void extract(Batch b, FILE *plan, Layer *layers, P embed) {
    float labels[64];
    for (int i = 0; i < b.base->rows; ++i) {
        uint32_t t, y, ids[MAX_T];
        float prompt[MAX_T];
        read_exact(plan, &t, 4);
        read_exact(plan, &y, 4);
        REQUIRE(t && t <= MAX_T && y < V, "bad Qwen length or target");
        read_exact(plan, ids, t * 4);
        for (unsigned j = 0; j < t; ++j) {
            REQUIRE(ids[j] < V, "bad Qwen token ID");
            prompt[j] = ids[j];
        }
        labels[i] = y;
        prefill(layers, embed, prompt, t, b.features->ptr + i * FF * 4, b.base->ptr + i * D * 4);
    }
    CHECK(kuMemcpyHtoD(b.labels->ptr, labels, b.labels->rows * 4));
}

static Id results[8];
Id kh_qwen_result(int64_t index) {
    REQUIRE(index >= 0 && index < 8, "bad Qwen output");
    return ku_get(results[index])->id;
}
void kh_qwen_prepare(const char *weights, const char *plan) {
    REQUIRE(kh_gpu(), "Qwen3.5-2B prefill requires CUDA");
    FILE *model = fopen(weights, "rb"), *data = fopen(plan, "rb");
    REQUIRE(model && data, "cannot open Qwen weights or plan");
    struct stat st;
    REQUIRE(!fstat(fileno(model), &st) && st.st_size == 4548221488LL, "wrong Qwen weight file size");
    void *map = mmap(NULL, st.st_size, PROT_READ, MAP_PRIVATE, fileno(model), 0);
    REQUIRE(map != MAP_FAILED, "cannot map Qwen weights");
    Source src = {data, map, st.st_size};
    char magic[8];
    uint32_t counts[2];
    read_exact(data, magic, 8);
    REQUIRE(!memcmp(magic, "FHQ35v1", 8), "wrong Qwen plan format");
    read_exact(data, counts, 8);
    Tensor *embed = matrix(&src, V, D), *gamma = vector(&src, D, RMS);
    Batch train = batch(counts[0]), test = batch(counts[1]);
    Layer layers[LAYERS];
    int mark = kh_mark();
    for (int i = 0; i < LAYERS; ++i)
        read_layer(&src, layers + i, i % 4 == 3);
    kh_sync();
    munmap(map, st.st_size);
    fclose(model);
    extract(train, data, layers, embed->ptr);
    extract(test, data, layers, embed->ptr);
    REQUIRE(fgetc(data) == EOF, "trailing data in Qwen plan");
    fclose(data);
    kh_sync();
    kh_rewind(mark);
    kh_trim();
    Id ids[] = {embed->id,        gamma->id,         train.features->id, train.base->id,
                train.labels->id, test.features->id, test.base->id,      test.labels->id};
    memcpy(results, ids, sizeof ids);
}
