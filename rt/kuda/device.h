// Freestanding Clang CUDA. libcuda JITs the resulting PTX, so building and
// running this library needs neither a CUDA SDK nor a vendor runtime.
#pragma once
#include <__clang_cuda_builtin_vars.h>
#include <stddef.h>
#include <stdint.h>
#define __global__ __attribute__((global))
#define __device__ __attribute__((device))
#define __shared__ __attribute__((shared))
#define __forceinline__ inline __attribute__((always_inline))
#define INFINITY __builtin_inff()
typedef float float4 __attribute__((ext_vector_type(4)));

__device__ inline float4 make_float4(float a, float b, float c, float d) { return {a, b, c, d}; }
__device__ inline float __shfl_down_sync(unsigned mask, float x, int delta) {
    float y;
    asm("shfl.sync.down.b32 %0, %1, %2, 31, %3;" : "=f"(y) : "f"(x), "r"(delta), "r"(mask));
    return y;
}
__device__ inline float fmaxf(float x, float y) { return __builtin_fmaxf(x, y); }
__device__ inline float sqrtf(float x) { return __builtin_sqrtf(x); }
__device__ inline float rsqrtf(float x) { return 1.0f / sqrtf(x); }
__device__ inline float expf(float x) {
    float y;
    asm("ex2.approx.f32 %0, %1;" : "=f"(y) : "f"(x * 1.44269504f));
    return y;
}
__device__ inline float logf(float x) {
    float y;
    asm("lg2.approx.f32 %0, %1;" : "=f"(y) : "f"(x));
    return y * 0.69314718f;
}
__device__ inline float powf(float x, float y) { return expf(y * logf(x)); }
__device__ inline float sinf(float x) {
    float y;
    asm("sin.approx.f32 %0, %1;" : "=f"(y) : "f"(x));
    return y;
}
__device__ inline float cosf(float x) {
    float y;
    asm("cos.approx.f32 %0, %1;" : "=f"(y) : "f"(x));
    return y;
}
