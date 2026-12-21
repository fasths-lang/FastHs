#pragma once
#include <kuda.h>

// FastHs KUDA extensions. One context owner submits work. A host buffer
// must remain pinned and unmodified through the last transfer's completion.
#ifdef __cplusplus
extern "C" {
#endif
CUresult kuMemAllocHost_v2(void **host, size_t bytes);
CUresult kuMemFreeHost(void *host);
CUresult kuMemcpyHtoDAsync_v2(CUdeviceptr dst, const void *src, size_t bytes, CUstream s);
CUresult kuMemcpyDtoHAsync_v2(void *dst, CUdeviceptr src, size_t bytes, CUstream s);
CUresult kuMemcpyDtoDAsync_v2(CUdeviceptr dst, CUdeviceptr src, size_t bytes, CUstream s);
#ifdef __cplusplus
}
#endif
