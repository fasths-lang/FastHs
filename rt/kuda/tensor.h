#pragma once
#include <kuda.h>
#include <stdint.h>

typedef int64_t Id;
typedef struct {
    CUdeviceptr ptr;
    int rows, cols;
    int bf16;
    Id id;
    size_t capacity;
} Tensor;

_Noreturn void fast_rt_panic(const char *);
void ku_check(CUresult r, const char *what);
#define CHECK(call) ku_check((call), #call)
#define REQUIRE(cond, msg)                                                                              \
    do {                                                                                                \
        if (!(cond))                                                                                    \
            fast_rt_panic("KUDA: " msg);                                                                \
    } while (0)
#define RUN(name, grid, block, ...) ku_run(#name, grid, block, (void *[]){__VA_ARGS__})
#define I32(v) (&(int){(v)})
#define F32(v) (&(float){(v)})
#define PTR(v) (&(CUdeviceptr){(v)})
#define BLOCKS(n) (1 + ((n) - 1) / 128)

void ku_run(const char *name, int grid, int block, void **args);
void ku_mm(CUdeviceptr a, CUdeviceptr b, CUdeviceptr c, int m, int n, int k, int flags);
Tensor *ku_tensor(int64_t rows, int64_t cols, int bf16);
Tensor *ku_get(Id id);
int64_t kh_mark(void);
void kh_rewind(int64_t mark);
void kh_sync(void);
int64_t kh_gpu(void);
void kh_trim(void);
