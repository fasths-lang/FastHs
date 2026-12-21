// Run only trusted raw launch vectors from kuda_training.py. No model files.
// Read each allocation once, preserving aliases, and return every byte.
#include <kuda.h>
#include <kuda_sim.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define CHECK(expr) do { CUresult rc_ = (expr); if (rc_) { \
    fprintf(stderr, "%s failed (%d)\n", #expr, rc_); exit(1); } } while (0)

static void read_exact(void *dst, size_t bytes) {
    if (fread(dst, 1, bytes, stdin) != bytes) {
        fprintf(stderr, "short kernel input\n");
        exit(1);
    }
}

static uint32_t field(void) {
    uint32_t x;
    read_exact(&x, sizeof x);
    return x;
}

static void trial(CUmodule mod) {
    char name[32];
    read_exact(name, sizeof name);
    uint32_t blocks = field(), count = field();
    if (name[31] || !count || count > 16 || !blocks) exit(1);
    CUfunction fn;
    CHECK(kuModuleGetFunction(&fn, mod, name));
    CUdeviceptr allocation[16] = {0}, address[16] = {0};
    uint32_t scalar[16], size[16] = {0};
    void *params[16];
    for (unsigned i = 0; i < count; ++i) {
        uint32_t tag = field(), value = field();
        params[i] = &address[i];
        if (tag == 0) {
            scalar[i] = value;
            params[i] = &scalar[i];
        } else if (tag == 1) {
            if (!value || value > (64u << 20)) exit(1);
            size[i] = value + 128;
            unsigned char *data = malloc(size[i]);
            if (!data) exit(1);
            memset(data, 0xa5, size[i]);
            read_exact(data + 64, value);
            CHECK(kuMemAlloc(&allocation[i], size[i]));
            CHECK(kuMemcpyHtoD(allocation[i], data, size[i]));
            address[i] = allocation[i] + 64;
            free(data);
        } else if (tag == 2 && value < i && address[value]) {
            address[i] = address[value];
        } else if (tag != 3 || value) exit(1);
    }
    CHECK(kuLaunchKernel(fn, blocks, 1, 1, 128, 1, 1, 0, NULL, params, NULL));
    CHECK(kuCtxSynchronize());
    for (unsigned i = 0; i < count; ++i) {
        if (!size[i]) continue;
        unsigned char *data = malloc(size[i]);
        if (!data) exit(1);
        CHECK(kuMemcpyDtoH(data, allocation[i], size[i]));
        if (fwrite(data, 1, size[i], stdout) != size[i]) exit(1);
        free(data);
        CHECK(kuMemFree(allocation[i]));
    }
}

int main(void) {
    char device[256];
    int major, minor;
    CUcontext ctx;
    CUmodule mod;
    CHECK(kuInit(0));
    CHECK(kuDeviceGetName(device, sizeof device, 0));
    CHECK(kuDeviceComputeCapability(&major, &minor, 0));
    const char *mode = getenv("FASTHS_KUDA");
    if (!mode || !((!strcmp(mode, "cpu") && strstr(device, "CPU")) ||
                   (!strcmp(mode, "cuda") && !strstr(device, "CPU") && major >= 7))) return 1;
    fprintf(stderr, "%s %d.%d\n", device, major, minor);
    CHECK(kuCtxCreate(&ctx, 0, 0));
    CHECK(kuModuleLoadData(&mod, &kuda_sim_module_ops));
    uint32_t count = field();
    if (!count || count > 1000) return 1;
    for (uint32_t i = 0; i < count; ++i) trial(mod);
    if (getchar() != EOF || ferror(stdin) || fflush(stdout)) return 1;
    CHECK(kuModuleUnload(mod));
    CHECK(kuCtxDestroy(ctx));
    return 0;
}
