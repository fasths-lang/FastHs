// Training kernels are included from kernels.cu for both backends.
#define INDEX ((int)(blockIdx.x * blockDim.x + threadIdx.x))

__global__ void scaled_causal(float *scores, int rows, float scale) {
    int i = INDEX;
    if (i < rows * rows)
        scores[i] = i % rows > i / rows ? -INFINITY : scores[i] * scale;
}

__global__ void softmax_backward(const float *p, const float *dy, float *dx, int rows, int cols,
                                 float scale) {
    int row = INDEX;
    if (row >= rows)
        return;
    int base = row * cols;
    float sum = 0;
    for (int i = base; i < base + cols; ++i)
        sum += dy[i] * p[i];
    for (int i = base; i < base + cols; ++i)
        dx[i] = p[i] * (dy[i] - sum) * scale;
}

// x gradient with a fixed RMS scale vector. The affine offset is zero.
__global__ void rms_backward(const float *x, const float *gamma, const float *dy, float *dx, int rows,
                             int cols, float eps) {
    int row = INDEX;
    if (row >= rows)
        return;
    int base = row * cols;
    float ss = 0, dot = 0;
    for (int j = 0; j < cols; ++j) {
        int i = base + j;
        ss += x[i] * x[i];
        dot += x[i] * dy[i] * gamma[j];
    }
    float inv = 1.0f / sqrtf(ss / cols + eps);
    for (int j = 0; j < cols; ++j) {
        int i = base + j;
        dx[i] = inv * (gamma[j] * dy[i] - x[i] * dot * inv * inv / cols);
    }
}

__global__ void silu_backward(const float *g, const float *u, const float *dy, float *dg, float *du,
                              int n) {
    int i = INDEX;
    if (i >= n)
        return;
    float x = g[i], s = 1.0f / (1.0f + expf(-x));
    dg[i] = dy[i] * u[i] * s * (1.0f + x * (1.0f - s));
    du[i] = dy[i] * x * s;
}

// Stable cross entropy from logits. Record both per-token loss and top-1.
// Casting a bad label to an index must never result in an invalid access.
__global__ void metrics(const float *z, const float *labels, float *out, int rows, int cols) {
    int r = blockIdx.x;
    if (r >= rows)
        return;
#ifdef KUDA_SIM
    if (threadIdx.x)
        return;
    int id = 0, stride = 1;
#else
    int id = threadIdx.x, stride = blockDim.x;
    __shared__ float red[32];
#endif
    z += r * cols;
    float high = -INFINITY;
    for (int j = id; j < cols; j += stride)
        high = fmaxf(high, z[j]);
#ifndef KUDA_SIM
    high = sm_block_reduce(high, red, 1);
#endif
    float sum = 0, best = -INFINITY;
    for (int j = id; j < cols; j += stride) {
        sum += expf(z[j] - high);
        if (z[j] == high)
            best = fmaxf(best, -(float)j);
    }
#ifndef KUDA_SIM
    sum = sm_block_reduce(sum, red, 0);
    best = sm_block_reduce(best, red, 1);
#endif
    if (id == 0) {
        float y = labels[r];
        int valid = y >= 0 && y < cols && (float)(int)y == y;
        out[2 * r] = valid ? (high - z[(int)y]) + logf(sum) : INFINITY;
        out[2 * r + 1] = -best;
    }
}

__global__ void ce_backward(float *prob, const float *labels, int rows, int cols) {
    int i = INDEX;
    if (i >= rows * cols)
        return;
    prob[i] = (prob[i] - (float)(i % cols == labels[i / cols])) / rows;
}

__global__ void adam_update(float *w, const float *grad, float *m, float *v, int n, float lr, float bc1,
                            float bc2) {
    int i = INDEX;
    if (i >= n)
        return;
    float g = grad[i];
    m[i] = 0.9f * m[i] + 0.1f * g;
    v[i] = 0.999f * v[i] + 0.001f * g * g;
    w[i] -= lr * (m[i] / bc1) / (sqrtf(v[i] / bc2) + 1e-8f);
}

// Split Qwen's interleaved [token, head, 2, dim] projection.
__global__ void unpack_qgate(const float *src, float *q, float *gate, int n, int dim) {
    int i = INDEX;
    if (i >= n)
        return;
    int j = (i / dim) * 2 * dim + i % dim;
    q[i] = src[j];
    gate[i] = src[j + dim];
}

// [T,8,256] queries with [T,2,256] shared keys/values. Each softmax
// row is one (time, query head), including the causal diagonal.
__global__ void gqa_scores(const float *q, const float *k, float *scores, int t) {
    int i = INDEX;
    if (i >= t * 8 * t)
        return;
    int row = i / t, col = i % t;
    if (col > row / 8) {
        scores[i] = -INFINITY;
        return;
    }
    k += (col * 2 + (row % 8) / 4) * 256;
    q += row * 256;
    float dot = 0;
    for (int j = 0; j < 256; ++j)
        dot += q[j] * k[j];
    scores[i] = dot * (1.0f / 16.0f);
}

__global__ void gqa_out(const float *p, const float *v, float *out, int t) {
    int i = INDEX;
    if (i >= t * 2048)
        return;
    int row = i / 256;
    v += (row % 8) / 4 * 256 + i % 256;
    float sum = 0;
    for (int j = 0; j <= row / 8; ++j)
        sum += p[row * t + j] * v[j * 512];
    out[i] = sum;
}

__global__ void embed_bf16(const float *weights, const float *ids, float *out, int n) {
    int i = INDEX;
    if (i < n)
        out[i] = bf(weights, (int)ids[i / 2048] * 2048 + i % 2048);
}
