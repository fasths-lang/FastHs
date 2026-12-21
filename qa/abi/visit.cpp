#include "visit.h"
#include <cassert>
#include <stdexcept>
#include <vector>

extern "C" int64_t collect(int64_t x, void *ctx) noexcept {
    try {
        if (x == 7) throw std::domain_error("rejected input");
        static_cast<std::vector<int64_t> *>(ctx)->push_back(x);
        return 0;
    } catch (...) {
        return 41;
    }
}

int main() {
    const std::vector<int64_t> input{INT64_MAX, -9, 2, 8};
    std::vector<int64_t> result;
    assert(fhs_visit64(input.data(), input.size(), collect, &result) == 41);
    assert((result == std::vector<int64_t>{INT64_MAX - 1, -26}));
    assert(fhs_visit64(&input[3], 1, collect, &result) == 0 && result.back() == 25);
}
