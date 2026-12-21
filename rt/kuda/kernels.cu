// Shared source for the KUDA CPU simulator and the Linux CUDA backend.
#ifdef KUDA_SIM
#include "kuda_sim_shim.h"
#undef __global__
#ifdef KUDA_DESCRIPTORS
#define __global__ KUDA_ENTRY
#else
#define __global__ static
#endif
#else
#include "device.h"
#include "mm.h"
#endif
#include "upstream/ops/vec_add.cu"
#include "upstream/ops/vec_mul.cu"
#include "upstream/ops/silu_mul.cu"
#include "upstream/ops/sigmoid_mul.cu"
#include "upstream/ops/softmax.cu"
#include "upstream/ops/rmsnorm.cu"
#include "upstream/ops/rope_neox_part.cu"
#include "upstream/ops/ssm_conv.cu"
#include "upstream/ops/gated_delta.cu"

// BF16 storage with FP32 arithmetic also works on pre-Ampere devices.
static __device__ inline float bf(const void *p, int i) {
    union {
        uint32_t u;
        float f;
    } bits;
    bits.u = (uint32_t)((const uint16_t *)p)[i] << 16;
    return bits.f;
}

// Bias is shared across rows and batches. Preserve NaN, map negative
// values and both signed zeros to +0. No intermediate global tensor.
static __device__ inline float bias_relu(float v, float bias) {
    float x = v + bias;
    return x <= 0.0f ? 0.0f : x;
}

#ifndef KUDA_SIM
// Complete FP32 panels only. Each thread owns one or two groups of
// four adjacent rows and columns. Padding keeps transposed A aligned.
template<int Tile>
static __device__ __forceinline__ void tiled_mm(const float *a, const float *b, float *c, int n, int k,
                                               const float *bias) {
    constexpr int groups = Tile / 64;
    __shared__ __attribute__((aligned(16))) float left[16][Tile+4];
    __shared__ float4 right[16][Tile/4];
    int tx = threadIdx.x, ty = threadIdx.y, tid = ty*16 + tx;
    int row = blockIdx.y*Tile, col = blockIdx.x*Tile;
    int ar = tid/4, ak = (tid%4)*4, bk = tid/(Tile/4), bc = tid%(Tile/4);
    float4 sum[4*groups][groups] = {};
    for (int t = 0; t < k; t += 16) {
        // Issue the next global reads before waiting for all warps to
        // finish consuming the previous panel. No final barrier needed.
        float4 av[groups], bv[groups];
#pragma unroll
        for (int g = 0; g < groups; ++g) {
            av[g] = *(const float4 *)(a + (row+ar+64*g)*k + t+ak);
            bv[g] = *(const float4 *)(b + (t+bk+(1024/Tile)*g)*n + col+4*bc);
        }
        if (t) __syncthreads();
#pragma unroll
        for (int g = 0; g < groups; ++g) {
#pragma unroll
            for (int u = 0; u < 4; ++u)
                left[ak+u][ar+64*g] = av[g][u];
            right[bk+(1024/Tile)*g][bc] = bv[g];
        }
        __syncthreads();
#pragma unroll
        for (int p = 0; p < 16; ++p)
#pragma unroll
            for (int r = 0; r < 4*groups; ++r)
#pragma unroll
                for (int s = 0; s < groups; ++s)
                    sum[r][s] += left[p][4*ty+r%4+64*(r/4)] * right[p][tx+16*s];
    }
#pragma unroll
    for (int r = 0; r < 4*groups; ++r)
#pragma unroll
        for (int s = 0; s < groups; ++s) {
            if (bias) {
#pragma unroll
                for (int u = 0; u < 4; ++u)
                    sum[r][s][u] = bias_relu(sum[r][s][u], bias[col+4*tx+64*s+u]);
            }
            *(float4 *)(c + (row+4*ty+r%4+64*(r/4))*n + col+4*tx+64*s) = sum[r][s];
        }
}
#endif

#ifdef __cplusplus
extern "C" {
#endif

// A or B may be transposed without materialising a copy. B can contain
// frozen BF16 weights. Edge tiles and transposes use one result per thread.
static __device__ inline void matrix_product(const float *a, const float *b, float *c, int m, int n, int k,
                                             int flags, const float *bias) {
#ifdef KUDA_SIM
    for (int z = 0; z < gridDim.z; ++z) {
        cpu_mm(a+z*m*k, b+z*k*n, c+z*m*n, m, n, k, flags);
        if (bias)
            for (int i = z*m*n; i < (z+1)*m*n; ++i)
                c[i] = bias_relu(c[i], bias[i%n]);
    }
#else
    int z = blockIdx.z;
    a += z*m*k;
    b += z*k*n;
    c += z*m*n;
    int tx = threadIdx.x, ty = threadIdx.y;
    int tile = KU_MM_TILE(m,n,k,flags,gridDim.z);
    if (tile == 128) {
        tiled_mm<128>(a,b,c,n,k,bias);
        return;
    }
    if (tile == 64) {
        tiled_mm<64>(a,b,c,n,k,bias);
        return;
    }
    __shared__ float x[16][17], y[16][17];
    int row = blockIdx.y * 16 + ty, col = blockIdx.x * 16 + tx;
    float v = 0;
    for (int t = 0; t < k; t += 16) {
        if (flags & 1) {
            int r = blockIdx.y * 16 + tx;
            x[tx][ty] = r < m && t + ty < k ? a[(t + ty) * m + r] : 0;
        } else {
            x[ty][tx] = row < m && t + tx < k ? a[row * k + t + tx] : 0;
        }
        int j = blockIdx.x * 16 + ty;
        int ok = (flags & 2) ? j < n && t + tx < k : col < n && t + ty < k;
        // A masked lane of a very wide or tall matrix can overflow int
        // even when every valid element fits. Guard the arithmetic too.
        int ix = ok ? ((flags & 2) ? j * k + t + tx : (t + ty) * n + col) : 0;
        float w = ok ? (flags & 4 ? bf(b, ix) : b[ix]) : 0;
        if (flags & 2)
            y[tx][ty] = w;
        else
            y[ty][tx] = w;
        __syncthreads();
#pragma unroll
        for (int i = 0; i < 16; ++i)
            v += x[ty][i] * y[i][tx];
        __syncthreads();
    }
    if (row < m && col < n)
        c[row * n + col] = bias ? bias_relu(v, bias[col]) : v;
#endif
}

__global__ void mm(const float *a, const float *b, float *c, int m, int n, int k, int flags) {
    matrix_product(a, b, c, m, n, k, flags, 0);
}

__global__ void mm_bias_relu(const float *a, const float *b, float *c, int m, int n, int k,
                            const float *bias) {
    matrix_product(a, b, c, m, n, k, 0, bias);
}

__global__ void mm_micro(const float *a, const float *b, float *c, int m, int n, int k,
                        const float *bias, int count) {
#ifdef KUDA_SIM
    for (int i = 0; i < count; ++i) {
#else
    int i = blockIdx.x * blockDim.x + threadIdx.x;
    if (i < count) {
#endif
        int row = i / n, col = i % n, z = row / m;
        float v = 0.0f;
        for (int p = 0; p < k; ++p)
            v += a[row*k+p] * b[(z*k+p)*n+col];
        c[i] = bias ? bias_relu(v, bias[col]) : v;
    }
}

#include "train.cu"

#ifdef __cplusplus
}
#endif
