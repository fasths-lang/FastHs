// Optional reference for bench/kuda.py. Build with the CUDA SDK and run in
// the same directory immediately after KUDA saves the GPU results.
// CUDA SDK: link with -lcublas -lcudart. CPU: -DKUDA_CPU_BLAS -lopenblas.
#ifdef KUDA_CPU_BLAS
#include <cblas.h>
#else
#include <cublas_v2.h>
#include <cuda_runtime_api.h>
#endif
#include <algorithm>
#include <chrono>
#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <fstream>
#include <string>
#include <vector>

#ifndef KUDA_CPU_BLAS
static void check(int status, int line) {
    if (status != 0) {
        std::fprintf(stderr, "CUDA or cuBLAS status %d at line %d\n", status, line);
        std::exit(1);
    }
}
#define CHECK(expr) check((expr), __LINE__)
#endif

static void uniform(std::vector<float>& v, uint32_t state) {
    for (float& value : v) {
        state = 1664525u*state + 1013904223u;
        value = (state >> 8)*0x1p-23f - 1.f;
    }
}

#ifndef KUDA_CPU_BLAS
// Same 64 resident pairs and synchronization boundaries as kuda_launch.hs.
// Keep separate outputs so the final packed call cannot hide earlier errors.
static void launches(cublasHandle_t handle, int n, int runs) {
    using namespace std::chrono;
    constexpr int batch = 64;
    const int stride = n*n, count = batch*stride;
    const size_t bytes = count*sizeof(float);
    std::vector<float> a(count), b(count), out(count);
    uniform(a, 123);
    uniform(b, 456);
    float *x, *y, *z;
    CHECK(cudaMalloc(reinterpret_cast<void**>(&x), bytes));
    CHECK(cudaMalloc(reinterpret_cast<void**>(&y), bytes));
    CHECK(cudaMalloc(reinterpret_cast<void**>(&z), 4*bytes));
    CHECK(cudaMemcpy(x, a.data(), bytes, cudaMemcpyHostToDevice));
    CHECK(cudaMemcpy(y, b.data(), bytes, cudaMemcpyHostToDevice));
    const float alpha = 1, beta = 0;
    const char *modes[] = {"single", "serial", "queued", "packed"};
    CHECK(cudaDeviceSynchronize());
    for (int i=-2; i<runs; ++i) {
        for (int mode=0; mode<4; ++mode) {
            float *dst = z + mode*count;
            auto start = steady_clock::now();
            if (mode == 3) {
                CHECK(cublasSgemmStridedBatched(handle, CUBLAS_OP_N, CUBLAS_OP_N, n,n,n, &alpha,
                      y,n,stride, x,n,stride, &beta, dst,n,stride, batch));
            } else {
                for (int j=0; j<(mode == 0 ? stride : count); j+=stride) {
                    CHECK(cublasSgemm(handle, CUBLAS_OP_N, CUBLAS_OP_N, n,n,n, &alpha,
                                      y+j,n, x+j,n, &beta, dst+j,n));
                    if (mode == 1) CHECK(cudaDeviceSynchronize());
                }
            }
            auto sent = steady_clock::now();
            CHECK(cudaDeviceSynchronize());
            auto end = steady_clock::now();
            if (i >= 0) std::printf("%d %s %lld %lld\n", n, modes[mode],
                (long long)duration_cast<nanoseconds>(sent-start).count(),
                (long long)duration_cast<nanoseconds>(end-sent).count());
        }
    }
    std::vector<double> reference(count);
    for (int s=0; s<count; s+=stride)
        for (int i=0; i<n; ++i)
            for (int k=0; k<n; ++k)
                for (int j=0; j<n; ++j)
                    reference[s+i*n+j] += double(a[s+i*n+k])*b[s+k*n+j];
    for (int mode=0; mode<4; ++mode) {
        int size = mode == 0 ? stride : count;
        CHECK(cudaMemcpy(out.data(), z+mode*count, size*sizeof(float), cudaMemcpyDeviceToHost));
        for (int j=0; j<size; ++j) {
            if (!(std::abs(out[j]-reference[j]) <= 2.e-5)) {
                std::fprintf(stderr, "mismatch n=%d mode=%s element=%d\n", n, modes[mode], j);
                std::exit(1);
            }
        }
    }
    CHECK(cudaFree(x));
    CHECK(cudaFree(y));
    CHECK(cudaFree(z));
}
#endif

template<typename Backend>
static void bench(Backend handle, int n, int runs, bool dump) {
    std::vector<float> a(n*n), b(n*n), c(n*n), want(n*n);
    uniform(a, 123);
    uniform(b, 456);
    const size_t bytes = a.size()*sizeof(float);
    std::ifstream file("build/gemm-"+std::to_string(n)+".fhk", std::ios::binary);
    uint32_t header[4];
    if (!file.read(reinterpret_cast<char*>(header), sizeof(header)) ||
        header[0] != 0x314b4846u || header[1] != 1 || header[2] != unsigned(n) ||
        header[3] != unsigned(n) || !file.read(reinterpret_cast<char*>(want.data()), bytes)) {
        std::fprintf(stderr, "missing or malformed KUDA output for %d\n", n);
        std::exit(1);
    }
#ifdef KUDA_CPU_BLAS
    std::vector<float> x(a), y(b), z(c.size());
    const auto timed = [&](bool transfer) {
        using namespace std::chrono;
        auto start = steady_clock::now();
        if (transfer) {
            std::copy(a.begin(), a.end(), x.begin());
            std::copy(b.begin(), b.end(), y.begin());
        }
        cblas_sgemm(CblasRowMajor, CblasNoTrans, CblasNoTrans, n,n,n,1.f,
                    x.data(),n,y.data(),n,0.f,z.data(),n);
        if (transfer) std::copy(z.begin(), z.end(), c.begin());
        return duration_cast<nanoseconds>(steady_clock::now()-start).count();
    };
#else
    float *x, *y, *z;
    CHECK(cudaMalloc(reinterpret_cast<void**>(&x), bytes));
    CHECK(cudaMalloc(reinterpret_cast<void**>(&y), bytes));
    CHECK(cudaMalloc(reinterpret_cast<void**>(&z), bytes));
    const auto copy = [&]() {
        CHECK(cudaMemcpy(x, a.data(), bytes, cudaMemcpyHostToDevice));
        CHECK(cudaMemcpy(y, b.data(), bytes, cudaMemcpyHostToDevice));
    };
    copy();
    const float alpha = 1, beta = 0;
    const auto timed = [&](bool transfer) {
        using namespace std::chrono;
        auto start = steady_clock::now();
        if (transfer) copy();
        // Column-major (AB)^T = B^T A^T. All matrices are square FP32.
        CHECK(cublasSgemm(handle, CUBLAS_OP_N, CUBLAS_OP_N, n, n, n, &alpha,
                          y, n, x, n, &beta, z, n));
        if (transfer) CHECK(cudaMemcpy(c.data(), z, bytes, cudaMemcpyDeviceToHost));
        CHECK(cudaDeviceSynchronize());
        return duration_cast<nanoseconds>(steady_clock::now()-start).count();
    };
#endif
    for (int i=-2; i<runs; ++i) {
        long long compute = timed(false);
        long long total = timed(true);
        float error = 0;
        for (size_t j=0; j<c.size(); ++j) {
            float diff = std::abs(c[j]-want[j]);
            // Only the extended sweep uses longer dots. Both results are
            // additionally checked against FP64 by kuda_scale.py.
            float atol = 1.e-4f * std::max(1.f, n/1024.f);
            if (!std::isfinite(diff) || diff > std::max(atol,1.e-5f*std::max(std::abs(c[j]),std::abs(want[j])))) {
                std::fprintf(stderr, "mismatch n=%d element=%zu\n", n, j);
                std::exit(1);
            }
            error = std::max(diff, error);
        }
        if (i >= 0) std::printf("%d %lld %lld %.9g\n", n, compute, total, error);
    }
    if (dump) {
        std::ofstream file("build/blas-"+std::to_string(n)+".bin", std::ios::binary);
        file.write(reinterpret_cast<const char*>(c.data()), bytes);
        file.close();
        if (!file) std::exit(1);
    }
#ifndef KUDA_CPU_BLAS
    CHECK(cudaFree(x));
    CHECK(cudaFree(y));
    CHECK(cudaFree(z));
#endif
}

int main(int argc, char** argv) {
    int runs = argc >= 2 ? std::atoi(argv[1]) : 9;
    bool large = argc == 3 && std::string(argv[2]) == "--large";
    bool small = argc == 3 && std::string(argv[2]) == "--launch";
    if (runs < 1 || runs > 100 || (argc > 2 && !large && !small)) return 2;
    const auto sweep = [&](auto handle) {
        for (int n : {32,128,512,1024,1536,2048,3072,4096})
            if (large || n <= 1024) bench(handle,n,runs,large);
    };
#ifdef KUDA_CPU_BLAS
    if (small) return 2;
    sweep(nullptr);
#else
    cublasHandle_t handle;
    CHECK(cublasCreate(&handle));
    int version;
    CHECK(cublasGetVersion(handle, &version));
    std::fprintf(stderr, "cuBLAS %d\n", version);
    if (small) {
        for (int n : {8,16,32,64}) launches(handle,n,runs);
    } else sweep(handle);
    CHECK(cublasDestroy(handle));
#endif
}
