#pragma once

// A single linear grid handles many independent short dot products.
// The host has checked positive dimensions and the complete output size.
#define KU_MM_MICRO(m,n,k,flags,batch) \
    ((flags) == 0 && (batch) >= 2 && (m)*(n) <= 64 && (k) <= 128)

/* Host and device must agree on the output footprint of each 16x16 block.
   Only use the unchecked path for complete, non-transposed FP32 tiles. */
#define KU_MM_WIDE(m,n,k,flags,batch) \
    ((flags) == 0 && (((m) >= 256 && (n) >= 256) || (batch) >= 16) && (k) >= 64 && \
     (m) % 64 == 0 && (n) % 64 == 0 && (k) % 16 == 0)

/* A stack of independent products supplies additional blocks along z.
   With fewer than 16 products keep smaller matrices on the 16x16 path. */
#define KU_MM_TILE(m,n,k,flags,batch) \
    (!KU_MM_WIDE(m,n,k,flags,batch) ? 16 : \
     ((m) % 128 == 0 && (n) % 128 == 0 && (m) * (n) >= 1024*1024 ? 128 : 64))
