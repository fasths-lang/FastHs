/* Modified for the FastHs Linux port. See rt/kuda/README.md. */
/*
 * sigmoid_mul.cu - output gate: y[i] = x[i] * sigmoid(g[i]), as applied to
 * the attention output of Qwen3.5 full attention layers.  y may alias x or g.
 * One thread per element.
 * Single source: nvcc -arch=sm_87 -cubin (GPU) or cc -x c -DKUDA_SIM (sim).
 */
#ifdef KUDA_SIM
#include "kuda_sim_shim.h"
#endif
#ifdef KUDA_SIM
#include <math.h>
#endif

#ifdef __cplusplus
extern "C" {
#endif

__global__ void sigmoid_mul(const float *x, const float *g, float *y, int n)
{
    int i = blockIdx.x * blockDim.x + threadIdx.x;
    if (i >= n)
        return;
    y[i] = x[i] / (1.0f + expf(-g[i]));
}

#ifdef __cplusplus
}
#endif
