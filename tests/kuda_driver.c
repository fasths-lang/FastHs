#include <kuda.h>
#include <kuda_sim.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define CHECK(e)                                                                                        \
    do {                                                                                                \
        CUresult r = (e);                                                                               \
        if (r) {                                                                                        \
            fprintf(stderr, "%s failed (%d)\n", #e, r);                                                 \
            return 1;                                                                                   \
        }                                                                                               \
    } while (0)

int main(void) {
    char device[128];
    CUcontext ctx;
    CUmodule mod;
    CUfunction func;
    CUdeviceptr p;
    CUstream stream;
    CUevent start, end;
    float ms;
    CHECK(kuInit(0));
    CHECK(kuDeviceGetName(device, sizeof device, 0));
    puts(device);
    const char *mode = getenv("FASTHS_KUDA");
    int major, minor;
    CHECK(kuDeviceComputeCapability(&major, &minor, 0));
    if (mode && !strcmp(mode, "cuda") && major < 7)
        return 1;
    if (mode && !strcmp(mode, "cpu") && !strstr(device, "CPU"))
        return 1;
    CHECK(kuCtxCreate(&ctx, 0, 0));
    CHECK(kuModuleLoadData(&mod, &kuda_sim_module_ops));
    CHECK(kuModuleGetFunction(&func, mod, "vec_add"));
    CHECK(kuStreamCreate(&stream, 0));
    CHECK(kuEventCreate(&start, 0));
    CHECK(kuEventCreate(&end, 0));
    int n = 259;
    float v[259];
    for (int i = 0; i < n; ++i)
        v[i] = i;
    CHECK(kuMemAlloc(&p, sizeof v));
    CHECK(kuMemcpyHtoD(p, v, sizeof v));
    CHECK(kuEventRecord(start, stream));
    void *args[] = {&p, &p, &p, &n};
    if (kuLaunchKernel(func, 0, 1, 1, 128, 1, 1, 0, stream, args, NULL) != KUDA_ERROR_INVALID_VALUE)
        return 1;
    CHECK(kuLaunchKernel(func, 3, 1, 1, 128, 1, 1, 0, stream, args, NULL));
    /* Repeat the resource checks with the device limits already cached. */
    if (kuLaunchKernel(func, 3, 1, 1, 1048576, 1, 1, 0, stream, args, NULL) != KUDA_ERROR_INVALID_VALUE ||
        kuLaunchKernel(func, 3, 1, 1, 128, 1, 1, ~0u, stream, args, NULL) != KUDA_ERROR_INVALID_VALUE)
        return 1;
    CHECK(kuEventRecord(end, stream));
    CHECK(kuEventSynchronize(end));
    CHECK(kuEventElapsedTime(&ms, start, end));
    CHECK(kuMemcpyDtoH(v, p, sizeof v));
    for (int i = 0; i < n; ++i)
        if (v[i] != 2 * i)
            return 1;
    if (major >= 7) {
        const char ptx[] = ".version 6.0\n.target sm_70\n.address_size 64\n"
                           ".visible .entry store_value(.param .u64 p, .param .f32 x) {\n"
                           ".reg .u64 a; .reg .f32 b; ld.param.u64 a, [p]; ld.param.f32 b, [x];\n"
                           "st.global.f32 [a], b; ret; }\n";
        CUmodule custom;
        CUfunction fn;
        CHECK(kuModuleLoadData(&custom, ptx));
        CUresult r = kuModuleGetFunction(&fn, custom, "store_value");
        // Older drivers still support all bundled kernels.
        if (r != KUDA_ERROR_NOT_SUPPORTED) {
            if (r)
                return 1;
            float value = 42;
            void *params[] = {&p, &value};
            CHECK(kuLaunchKernel(fn, 1, 1, 1, 1, 1, 1, 0, NULL, params, NULL));
            CHECK(kuMemcpyDtoH(v, p, sizeof(float)));
            if (v[0] != value)
                return 1;
            puts("user PTX OK");
        }
        CHECK(kuModuleUnload(custom));
    }
    CHECK(kuMemFree(p));
    CHECK(kuModuleUnload(mod));
    if (kuLaunchKernel(func, 1, 1, 1, 1, 1, 1, 0, NULL, args, NULL) != KUDA_ERROR_INVALID_HANDLE)
        return 1;
    CHECK(kuCtxDestroy(ctx));
    puts("KUDA driver OK");
    return 0;
}
