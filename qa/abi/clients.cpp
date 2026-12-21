// Test-only C ABI. Callers own all buffers. Nothing is retained after return.
#include <cstdint>
#include <limits>

extern "C" std::int64_t fhs_affine(std::int64_t);
using Visitor = int (*)(std::int64_t);

// Return the callback status without processing any further elements.
extern "C" int fhs_visit(const std::int64_t *xs, int n, Visitor visit) noexcept {
    if (n < 0 || !visit || (n && !xs)) return -1;
    for (int i = 0; i < n; ++i) {
        const int status = visit(fhs_affine(xs[i]));
        if (status) return status;
    }
    return 0;
}

// R .C uses 32-bit integer vectors. Reserve INT_MIN for NA and validate
// the entire conversion before writing any result, including earlier lanes.
extern "C" void fhs_r_map(const int *xs, const int *n, int *out, int *status) noexcept {
    static_assert(sizeof(int) == 4);
    *status = -1;
    if (*n < 0) return;
    for (int i = 0; i < *n; ++i) {
        const auto v = fhs_affine(xs[i]);
        if (v <= std::numeric_limits<int>::min() || v > std::numeric_limits<int>::max()) {
            *status = 1;
            return;
        }
    }
    for (int i = 0; i < *n; ++i) out[i] = static_cast<int>(fhs_affine(xs[i]));
    *status = 0;
}
