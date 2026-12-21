/* Test-only observer. Check the extent before invoking the actual helper. */
#include <stdint.h>

extern void fast_rt_panic(const char *msg);

static int64_t expected_src;
static int64_t expected_size;
static int64_t observations;

void abi_expect_copy(void *src, int64_t n) {
    if (expected_src || !src) fast_rt_panic("invalid copy expectation");
    expected_src = (int64_t)(uintptr_t)src;
    expected_size = n;
}

void abi_check_copy(int64_t src, int64_t n) {
    if (expected_src) {
        if (expected_src != src || expected_size != n)
            fast_rt_panic("unexpected copy extent");
        expected_src = 0;
        ++observations;
    }
}

int64_t abi_copy_observations(void) {
    return expected_src ? -1 : observations;
}
