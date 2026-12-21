// Linux/WSL backend for the EwokOS KUDA driver. Only the driver has to be
// installed. Keep KUDA handles, validation and parameter packing in the core.
#include "internal.h"
#include "async.h"
#include <kuda_sim.h>
#include <dlfcn.h>
#include <stdlib.h>
#include <string.h>

extern const char fasths_ptx[];

// All bindings are resolved before advertising a device. CU* handles in
// these signatures are native driver handles, stored behind be_priv.
// clang-format off
#define DRIVER(X) \
    X(Init) X(DeviceGetCount) X(DeviceGetAttribute) X(DeviceTotalMem_v2) X(DeviceGetName) \
    X(CtxCreate_v2) X(CtxDestroy_v2) X(CtxSynchronize) \
    X(MemAlloc_v2) X(MemFree_v2) X(MemGetInfo_v2) X(MemcpyHtoD_v2) X(MemcpyDtoH_v2) \
    X(MemcpyDtoD_v2) X(MemsetD8_v2) X(MemsetD32_v2) \
    X(MemAllocHost_v2) X(MemFreeHost) X(MemcpyHtoDAsync_v2) X(MemcpyDtoHAsync_v2) X(MemcpyDtoDAsync_v2) \
    X(ModuleLoadData) X(ModuleUnload) X(ModuleGetFunction) X(FuncGetAttribute) \
    X(FuncSetAttribute) X(LaunchKernel) X(StreamCreate) X(StreamDestroy_v2) \
    X(StreamSynchronize) X(StreamQuery) X(StreamWaitEvent) X(EventCreate) \
    X(EventDestroy_v2) X(EventRecord) X(EventSynchronize) X(EventQuery) X(EventElapsedTime)
// clang-format on
#define FIELD(name) static __typeof__(&ku##name) cu##name;
DRIVER(FIELD)
static CUresult (*param_info)(CUfunction, size_t, size_t *, size_t *);

static int probe(void) {
    void *lib = dlopen("libcuda.so.1", RTLD_NOW | RTLD_LOCAL);
    if (!lib)
        return 0;
#define LOAD(name)                                                                                      \
    if (!(cu##name = dlsym(lib, "cu" #name)))                                                           \
        goto failed;
    DRIVER(LOAD)
    param_info = dlsym(lib, "cuFuncGetParamInfo");
    int count = 0, major = 0;
    if (cuInit(0) || cuDeviceGetCount(&count) || count < 1 ||
        cuDeviceGetAttribute(&major, KU_DEVICE_ATTRIBUTE_COMPUTE_CAPABILITY_MAJOR, 0) || major < 7)
        goto failed;
    return 1; // single owner, first CUDA-visible device
failed:
    dlclose(lib);
    return 0;
}

static CUresult device_name(CUdevice dev, char *name, int len) {
    return cuDeviceGetName(name, len, dev);
}
static CUresult device_attr(CUdevice dev, CUdevice_attribute attr, int *v) {
    // check_dims and the shared-memory checks query these immutable
    // limits ten times per dispatch. Only device 0 has a single owner.
    // Zero means uncached. Never cache a driver error or a mutable field.
    static int limits[KU_DEVICE_ATTRIBUTE_MAX_SHARED_MEMORY_PER_BLOCK_OPTIN + 1];
    if (dev == 0 && ((attr >= KU_DEVICE_ATTRIBUTE_MAX_THREADS_PER_BLOCK &&
                      attr <= KU_DEVICE_ATTRIBUTE_MAX_SHARED_MEMORY_PER_BLOCK) ||
                     attr == KU_DEVICE_ATTRIBUTE_MAX_SHARED_MEMORY_PER_BLOCK_OPTIN)) {
        if (limits[attr]) {
            *v = limits[attr];
            return KUDA_SUCCESS;
        }
        CUresult r = cuDeviceGetAttribute(v, attr, dev);
        if (!r) limits[attr] = *v;
        return r;
    }
    return cuDeviceGetAttribute(v, attr, dev);
}
static CUresult total_mem(CUdevice dev, size_t *n) { return cuDeviceTotalMem_v2(n, dev); }
static CUresult create(CUcontext ctx) {
    if (kuda_ctx_list)
        return KUDA_ERROR_NOT_SUPPORTED;
    CUcontext native = NULL;
    CUresult r = cuCtxCreate_v2(&native, ctx->flags, ctx->dev);
    ctx->be_priv = native;
    return r;
}
static CUresult destroy(CUcontext c) { return cuCtxDestroy_v2(c->be_priv); }
static CUresult sync_ctx(CUcontext c) { return cuCtxSynchronize(); }

typedef struct {
    CUmodule native;
    CUfunction funcs[KUDA_MAX_KERNELS];
} Module;

static CUresult bind_kernel(Module *m, int i, struct kuda_kernel_info *k, int builtin) {
    CUfunction f;
    CUresult r = cuModuleGetFunction(&f, m->native, k->name);
    if (r)
        return r;
    if (!param_info && !builtin)
        return KUDA_ERROR_NOT_SUPPORTED;
    if (param_info) {
        for (unsigned j = 0;; ++j) {
            size_t offset, size;
            r = param_info(f, j, &offset, &size);
            if (r == KUDA_ERROR_INVALID_VALUE) {
                if (builtin && j != k->nparams)
                    return KUDA_ERROR_INVALID_IMAGE;
                k->nparams = j;
                break;
            }
            if (r)
                return r;
            if (j >= KUDA_MAX_PARAMS || size > UINT16_MAX || offset > UINT16_MAX - size)
                return KUDA_ERROR_NOT_SUPPORTED;
            if (builtin && (k->params[j].offset != offset || k->params[j].size != size))
                return KUDA_ERROR_INVALID_IMAGE;
            k->params[j] = (struct kuda_param){j, offset, size};
            k->param_total = offset + size;
        }
    }
    int shared, regs;
    if ((r = cuFuncGetAttribute(&shared, KU_FUNC_ATTRIBUTE_SHARED_SIZE_BYTES, f)) ||
        (r = cuFuncGetAttribute(&regs, KU_FUNC_ATTRIBUTE_NUM_REGS, f)))
        return r;
    k->shared_size = shared;
    k->reg_count = regs;
    m->funcs[i] = f;
    return KUDA_SUCCESS;
}

// For user PTX/cubin, obtain the actual parameter layout on first lookup.
static CUresult lookup(CUmodule mod, const char *name, const struct kuda_kernel_info **out) {
    if (strlen(name) >= KUDA_NAME_MAX || mod->nkernels >= KUDA_MAX_KERNELS)
        return KUDA_ERROR_NOT_SUPPORTED;
    struct kuda_kernel_info *k = &mod->kernels[mod->nkernels];
    memset(k, 0, sizeof(*k));
    strcpy(k->name, name);
    CUresult r = bind_kernel(mod->be_priv, mod->nkernels, k, 0);
    if (r)
        return r;
    ++mod->nkernels;
    *out = k;
    return KUDA_SUCCESS;
}

static CUresult load(CUmodule mod, const void *image, size_t n) {
    Module *m = calloc(1, sizeof(*m));
    if (!m)
        return KUDA_ERROR_OUT_OF_MEMORY;
    // kuModuleLoad files may lack the terminating NUL required for PTX.
    if (n != (size_t)-1) {
        mod->image_copy = calloc(1, n + 1);
        if (!mod->image_copy) {
            free(m);
            return KUDA_ERROR_OUT_OF_MEMORY;
        }
        memcpy(mod->image_copy, image, n);
        image = mod->image_copy;
    }
    CUresult r = cuModuleLoadData(&m->native, image);
    if (r) {
        free(m);
        return r;
    }
    for (int i = 0; i < mod->nkernels; ++i) {
        r = bind_kernel(m, i, &mod->kernels[i], 1);
        if (r) {
            cuModuleUnload(m->native);
            free(m);
            return r;
        }
    }
    mod->be_priv = m;
    return KUDA_SUCCESS;
}
static CUresult load_ops(CUmodule mod) {
    if (mod->be_priv != &kuda_sim_module_ops)
        return KUDA_ERROR_NOT_SUPPORTED;
    return load(mod, fasths_ptx, (size_t)-1);
}
static CUresult unload(CUmodule mod) {
    Module *m = mod->be_priv;
    CUresult r = cuModuleUnload(m->native);
    free(m);
    return r;
}

static CUstream stream(CUstream s) { return s ? s->be_priv : NULL; }

// The simulator runs submissions to completion in the calling thread.
// Never pass a stale stream or a KUDA wrapper to a native driver entry.
static CUresult check_copy(CUstream s, CUcontext *ctx) {
    CUresult r = kuda_current_ctx(ctx);
    if (r)
        return r;
    return s && (!kuda_stream_live(s) || s->ctx != *ctx) ? KUDA_ERROR_INVALID_HANDLE : KUDA_SUCCESS;
}
static CUresult pin(void **host, size_t bytes) { return cuMemAllocHost_v2(host, bytes); }
static CUresult unpin(void *host) { return cuMemFreeHost(host); }
static CUresult send_async(CUdeviceptr d, const void *h, size_t n, CUstream s) {
    return cuMemcpyHtoDAsync_v2(d, h, n, stream(s));
}
static CUresult receive_async(void *h, CUdeviceptr d, size_t n, CUstream s) {
    return cuMemcpyDtoHAsync_v2(h, d, n, stream(s));
}
static CUresult copy_async(CUdeviceptr d, CUdeviceptr src, size_t n, CUstream s) {
    return cuMemcpyDtoDAsync_v2(d, src, n, stream(s));
}
CUresult kuMemAllocHost_v2(void **host, size_t bytes) {
    CUcontext ctx;
    CUresult r = check_copy(NULL, &ctx);
    if (r)
        return r;
    if (!host || !bytes)
        return KUDA_ERROR_INVALID_VALUE;
    if (ctx->be != kuda_backend_sim())
        return pin(host, bytes);
    *host = malloc(bytes);
    return *host ? KUDA_SUCCESS : KUDA_ERROR_OUT_OF_MEMORY;
}
CUresult kuMemFreeHost(void *host) {
    CUcontext ctx;
    CUresult r = check_copy(NULL, &ctx);
    if (r)
        return r;
    if (!host)
        return KUDA_ERROR_INVALID_VALUE;
    if (ctx->be != kuda_backend_sim())
        return unpin(host);
    free(host);
    return KUDA_SUCCESS;
}
CUresult kuMemcpyHtoDAsync_v2(CUdeviceptr dst, const void *src, size_t n, CUstream s) {
    CUcontext ctx;
    CUresult r = check_copy(s, &ctx);
    if (r)
        return r;
    if (!dst || !src)
        return KUDA_ERROR_INVALID_VALUE;
    return ctx->be == kuda_backend_sim() ? kuMemcpyHtoD_v2(dst, src, n) : send_async(dst, src, n, s);
}
CUresult kuMemcpyDtoHAsync_v2(void *dst, CUdeviceptr src, size_t n, CUstream s) {
    CUcontext ctx;
    CUresult r = check_copy(s, &ctx);
    if (r)
        return r;
    if (!dst || !src)
        return KUDA_ERROR_INVALID_VALUE;
    return ctx->be == kuda_backend_sim() ? kuMemcpyDtoH_v2(dst, src, n) : receive_async(dst, src, n, s);
}
CUresult kuMemcpyDtoDAsync_v2(CUdeviceptr dst, CUdeviceptr src, size_t n, CUstream s) {
    CUcontext ctx;
    CUresult r = check_copy(s, &ctx);
    if (r)
        return r;
    if (!dst || !src)
        return KUDA_ERROR_INVALID_VALUE;
    return ctx->be == kuda_backend_sim() ? kuMemcpyDtoD_v2(dst, src, n) : copy_async(dst, src, n, s);
}
static CUresult launch(CUcontext ctx, CUfunction f, const struct kuda_launch_cfg *cfg) {
    Module *m = f->mod->be_priv;
    CUfunction fn = m->funcs[f->kernel - f->mod->kernels];
    if (f->dyn_smem_set) {
        CUresult r =
            cuFuncSetAttribute(fn, KU_FUNC_ATTRIBUTE_MAX_DYNAMIC_SHARED_SIZE_BYTES, f->max_dyn_smem);
        if (r)
            return r;
    }
    void *args[] = {KU_LAUNCH_PARAM_BUFFER_POINTER, (void *)cfg->params, KU_LAUNCH_PARAM_BUFFER_SIZE,
                    (void *)&cfg->params_size, KU_LAUNCH_PARAM_END};
    return cuLaunchKernel(fn, cfg->grid[0], cfg->grid[1], cfg->grid[2], cfg->block[0], cfg->block[1],
                          cfg->block[2], cfg->smem - f->kernel->shared_size, stream(cfg->stream), NULL,
                          cfg->params_size ? args : NULL);
}

static CUresult alloc(CUcontext c, CUdeviceptr *p, size_t n) { return cuMemAlloc_v2(p, n); }
static CUresult cuda_release(CUcontext c, CUdeviceptr p) { return cuMemFree_v2(p); }
static CUresult info(CUcontext c, size_t *a, size_t *b) { return cuMemGetInfo_v2(a, b); }
static CUresult h2d(CUcontext c, CUdeviceptr d, const void *s, size_t n) {
    return cuMemcpyHtoD_v2(d, s, n);
}
static CUresult d2h(CUcontext c, void *d, CUdeviceptr s, size_t n) { return cuMemcpyDtoH_v2(d, s, n); }
static CUresult d2d(CUcontext c, CUdeviceptr d, CUdeviceptr s, size_t n) {
    return cuMemcpyDtoD_v2(d, s, n);
}
static CUresult set8(CUcontext c, CUdeviceptr p, unsigned char v, size_t n) {
    return cuMemsetD8_v2(p, v, n);
}
static CUresult set32(CUcontext c, CUdeviceptr p, unsigned v, size_t n) {
    return cuMemsetD32_v2(p, v, n);
}
static CUresult new_stream(CUstream s) {
    CUstream native = NULL;
    CUresult r = cuStreamCreate(&native, s->flags);
    s->be_priv = native;
    return r;
}
static CUresult del_stream(CUstream s) { return cuStreamDestroy_v2(stream(s)); }
static CUresult stream_sync(CUcontext c, CUstream s) { return cuStreamSynchronize(stream(s)); }
static CUresult stream_query(CUcontext c, CUstream s) { return cuStreamQuery(stream(s)); }
static CUresult wait_event(CUcontext c, CUstream s, CUevent e, unsigned flags) {
    return cuStreamWaitEvent(stream(s), e->be_priv, flags);
}
static CUresult new_event(CUevent e) {
    CUevent native = NULL;
    CUresult r = cuEventCreate(&native, e->flags);
    e->be_priv = native;
    return r;
}
static CUresult del_event(CUevent e) { return cuEventDestroy_v2(e->be_priv); }
static CUresult record(CUevent e, CUstream s) { return cuEventRecord(e->be_priv, stream(s)); }
static CUresult event_sync(CUevent e) { return cuEventSynchronize(e->be_priv); }
static CUresult event_query(CUevent e) { return cuEventQuery(e->be_priv); }
static CUresult elapsed(CUevent a, CUevent b, float *ms) {
    return cuEventElapsedTime(ms, a->be_priv, b->be_priv);
}

const struct kuda_backend *kuda_backend_bsp(void) {
    static const struct kuda_backend backend = {
        .name = "cuda",
        .probe = probe,
        .device_name = device_name,
        .device_attr = device_attr,
        .device_total_mem = total_mem,
        .ctx_create = create,
        .ctx_destroy = destroy,
        .ctx_sync = sync_ctx,
        .module_load_image = load,
        .module_load = load_ops,
        .lookup = lookup,
        .module_unload = unload,
        .launch = launch,
        .mem_alloc = alloc,
        .mem_free = cuda_release,
        .mem_info = info,
        .memcpy_h2d = h2d,
        .memcpy_d2h = d2h,
        .memcpy_d2d = d2d,
        .memset_d8 = set8,
        .memset_d32 = set32,
        .stream_create = new_stream,
        .stream_destroy = del_stream,
        .stream_sync = stream_sync,
        .stream_query = stream_query,
        .stream_wait_event = wait_event,
        .event_create = new_event,
        .event_destroy = del_event,
        .event_record = record,
        .event_sync = event_sync,
        .event_query = event_query,
        .event_elapsed = elapsed,
    };
    return &backend;
}
