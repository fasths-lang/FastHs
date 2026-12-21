// Diagnostic companion to kuda_scale.py. Compile twice, with the KUDA C
// driver and with -DUSE_CUBLAS. Both variants check the whole final result.
#include <algorithm>
#include <chrono>
#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <fstream>
#include <string>
#include <vector>
#ifdef USE_CUBLAS
#include <cublas_v2.h>
#include <cuda_runtime_api.h>
#else
extern "C" {
#include <kuda.h>
#include <kuda_sim.h>
}
#include "../rt/kuda/mm.h"
#endif

static void check(int error, int line) {
    if (!error) return;
    std::fprintf(stderr, "GPU error %d at line %d\n", error, line);
    std::exit(1);
}
#define CHECK(expr) check((expr), __LINE__)

static void fill(std::vector<float>& values, uint32_t seed) {
    for (float& v : values) {
        seed = seed*1664525u + 1013904223u;
        v = (seed >> 8)*0x1p-23f-1.f;
    }
}

int main() {
    using namespace std::chrono;
    constexpr int group = 8;
#ifdef USE_CUBLAS
    setenv("NVIDIA_TF32_OVERRIDE", "0", 1);
    cublasHandle_t handle;
    cudaEvent_t begin, end;
    CHECK(cublasCreate(&handle));
    CHECK(cudaEventCreate(&begin));
    CHECK(cudaEventCreate(&end));
#else
    setenv("FASTHS_KUDA", "cuda", 1);
    CUcontext ctx;
    CUmodule mod;
    CUfunction mm;
    CUevent begin, end;
    CHECK(kuInit(0));
    CHECK(kuCtxCreate(&ctx, 0, 0));
    CHECK(kuModuleLoadData(&mod, &kuda_sim_module_ops));
    CHECK(kuModuleGetFunction(&mm, mod, "mm"));
    CHECK(kuEventCreate(&begin, 0));
    CHECK(kuEventCreate(&end, 0));
#endif
    for (int n : {512, 1024, 1536, 2048, 3072, 4096}) {
        std::vector<float> a(n*n), b(n*n), c(n*n), want(n*n);
        fill(a, 123);
        fill(b, 456);
        size_t bytes = a.size()*sizeof(float);
        std::ifstream f("build/gemm-"+std::to_string(n)+".fhk", std::ios::binary);
        uint32_t header[4];
        if (!f.read(reinterpret_cast<char*>(header), sizeof(header)) ||
            header[0]!=0x314b4846u || header[1]!=1 || header[2]!=unsigned(n) || header[3]!=unsigned(n) ||
            !f.read(reinterpret_cast<char*>(want.data()), bytes)) return 2;
#ifdef USE_CUBLAS
        float *x, *y, *z;
        CHECK(cudaMalloc(reinterpret_cast<void**>(&x), bytes));
        CHECK(cudaMalloc(reinterpret_cast<void**>(&y), bytes));
        CHECK(cudaMalloc(reinterpret_cast<void**>(&z), bytes));
        const float alpha=1, beta=0;
#else
        CUdeviceptr x,y,z;
        CHECK(kuMemAlloc(&x, bytes));
        CHECK(kuMemAlloc(&y, bytes));
        CHECK(kuMemAlloc(&z, bytes));
        int flags=0, blocks=n/KU_MM_TILE(n,n,n,flags,1);
        void *params[] = {&x,&y,&z,&n,&n,&n,&flags};
#endif
        for (int trial=-2; trial<11; ++trial) {
            float ms;
            auto start=steady_clock::now();
#ifdef USE_CUBLAS
            CHECK(cudaMemcpy(x,a.data(),bytes,cudaMemcpyHostToDevice));
            CHECK(cudaMemcpy(y,b.data(),bytes,cudaMemcpyHostToDevice));
            CHECK(cudaDeviceSynchronize());
            auto sent=steady_clock::now();
            CHECK(cudaEventRecord(begin));
            for (int j=0; j<group; ++j)
                CHECK(cublasSgemm(handle,CUBLAS_OP_N,CUBLAS_OP_N,n,n,n,&alpha,y,n,x,n,&beta,z,n));
            CHECK(cudaEventRecord(end));
            CHECK(cudaEventSynchronize(end));
            CHECK(cudaEventElapsedTime(&ms, begin, end));
            auto done=steady_clock::now();
            CHECK(cudaMemcpy(c.data(),z,bytes,cudaMemcpyDeviceToHost));
#else
            CHECK(kuMemcpyHtoD(x,a.data(),bytes));
            CHECK(kuMemcpyHtoD(y,b.data(),bytes));
            CHECK(kuCtxSynchronize());
            auto sent=steady_clock::now();
            CHECK(kuEventRecord(begin,nullptr));
            for (int j=0; j<group; ++j)
                CHECK(kuLaunchKernel(mm,blocks,blocks,1,16,16,1,0,nullptr,params,nullptr));
            CHECK(kuEventRecord(end,nullptr));
            CHECK(kuEventSynchronize(end));
            CHECK(kuEventElapsedTime(&ms, begin, end));
            auto done=steady_clock::now();
            CHECK(kuMemcpyDtoH(c.data(),z,bytes));
#endif
            auto received=steady_clock::now();
            if (!std::isfinite(ms) || ms<=0) return 3;
            for (size_t j=0; j<c.size(); ++j) {
#ifdef USE_CUBLAS
                float tol=std::max(1.e-4f*std::max(1.f,n/1024.f),1.e-5f*std::abs(want[j]));
                if (!(std::abs(c[j]-want[j])<=tol)) return 4;
#else
                if (c[j]!=want[j]) return 4;
#endif
            }
            if (trial>=0) std::printf("%d %.9g %lld %lld\n", n, ms/group,
                (long long)duration_cast<nanoseconds>(sent-start).count(),
                (long long)duration_cast<nanoseconds>(received-done).count());
        }
#ifdef USE_CUBLAS
        CHECK(cudaFree(x)); CHECK(cudaFree(y)); CHECK(cudaFree(z));
#else
        CHECK(kuMemFree(x)); CHECK(kuMemFree(y)); CHECK(kuMemFree(z));
#endif
    }
#ifdef USE_CUBLAS
    CHECK(cudaEventDestroy(begin)); CHECK(cudaEventDestroy(end));
    CHECK(cublasDestroy(handle));
#else
    CHECK(kuEventDestroy(begin)); CHECK(kuEventDestroy(end));
    CHECK(kuModuleUnload(mod)); CHECK(kuCtxDestroy(ctx));
#endif
}
